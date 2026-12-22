use crate::failure::{Context, Result};
use forge_provider_api::catalog::{
    McpDefinition, McpStatus, McpToolDefinition, McpTransportKind, ResourceScope, SkillDefinition,
};
use forge_provider_api::context::{
    ContextBreakdown, ContextCategory, ContextCategoryKind, ContextEntry, ContextPresence,
    ContextSection, ContextSource, ContextUsage,
};
use forge_provider_api::{
    CheckpointId, Compaction, CompactionState, FailureDisposition, ProviderError,
    ProviderFailureKind, ProviderModel, ProviderOperation, ProviderPhase,
};
use copilot_sdk::rpc::*;
use copilot_sdk::session_events::{ReasoningSummary, SkillSource};
use copilot_sdk::types::ContextTier;
use copilot_sdk::{SessionId, SetModelOptions};
use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::Path;
use std::sync::Arc;

#[derive(Clone)]
pub struct CopilotClient {
    pub(crate) inner: copilot_sdk::Client,
    pub(crate) generation: super::client_generation::ClientGeneration,
}

pub struct CopilotSession {
    pub(crate) agent_settings: tokio::sync::Mutex<crate::agent_settings::AgentSettings>,
    pub(crate) inner: Arc<copilot_sdk::session::Session>,
    pub(crate) events: crate::events::intake::SessionIntake,
    pub(crate) generation: super::client_generation::ClientGeneration,
    pub(crate) instructions:
        Arc<std::sync::Mutex<forge_provider_runtime::instructions::InstructionTracker>>,
    pub(super) disabled_instruction_sources: std::sync::Mutex<BTreeSet<String>>,
}

/// Distinguish a removed input from an ordinary stop that kept the original history.
pub(super) enum Withdrawal {
    Removed,
    Interrupted,
    Refused,
}

/// Translate an inclusive Forge checkpoint into Copilot's exclusive fork boundary.
pub(super) enum ForkCut {
    Before(CheckpointId),
    Tip,
}

fn skill_definition(skill: Skill) -> SkillDefinition {
    SkillDefinition {
        scope: match skill.source {
            SkillSource::Project => Some(ResourceScope::Workspace),
            SkillSource::PersonalCopilot | SkillSource::PersonalAgents => {
                Some(ResourceScope::Global)
            }
            _ => None,
        },
        resource_id: None,
        name: skill.name,
        description: skill.description,
        enabled: skill.enabled,
        user_invocable: skill.user_invocable,
        path: skill.path,
        source: Some(
            match skill.source {
                SkillSource::Project => "project",
                SkillSource::Inherited => "inherited",
                SkillSource::PersonalCopilot => "personal-copilot",
                SkillSource::PersonalAgents => "personal-agents",
                SkillSource::Plugin => "plugin",
                SkillSource::Custom => "custom",
                SkillSource::Builtin => "builtin",
                SkillSource::Sdk => "sdk",
                SkillSource::Mcp => "mcp",
                SkillSource::Unknown => "Unknown",
            }
            .to_owned(),
        ),
        argument_hint: skill.argument_hint,
    }
}

impl CopilotClient {
    /// Bind a native transport to its single shared health generation.
    pub(super) fn new(
        inner: copilot_sdk::Client,
        spill_directory: Option<super::file_change::SpillDirectory>,
    ) -> Self {
        Self {
            generation: super::client_generation::ClientGeneration::new(
                inner.clone(),
                spill_directory,
            ),
            inner,
        }
    }

    /// Force the SDK transport and its owned process to stop.
    pub(crate) fn force_stop(&self) {
        self.inner.force_stop();
    }

    /// Collect the SDK runtime before marking its shared generation unavailable.
    pub(crate) async fn stop(&self) -> Result<(), copilot_sdk::StopErrors> {
        self.inner.stop().await?;
        self.generation.mark_stopped();
        Ok(())
    }

    /// Reject session reuse after any reader has lost this shared transport.
    pub(crate) fn ensure_healthy(&self) -> Result<(), ProviderError> {
        self.generation.ensure_healthy()
    }

    pub async fn models(&self) -> Result<Vec<ProviderModel>, ProviderError> {
        let result: Result<Vec<ProviderModel>> = async {
            let models = crate::transport::request::typed("models.list", self.inner.list_models())
                .await
                .context("list Copilot models")?;
            let mut models: Vec<_> = models
                .into_iter()
                .map(super::catalog::model_descriptor)
                .collect();
            super::catalog::order_models(&mut models);
            Ok(models)
        }
        .await;
        result.map_err(|error| {
            super::error::contextual_failure(
                ProviderOperation::TurnStart,
                ProviderFailureKind::Transport,
                error,
            )
        })
    }

    /// Workspace discovery has no session-specific overrides or selected skill roots.
    pub async fn discover_skills(
        &self,
        workspace: String,
    ) -> Result<Vec<SkillDefinition>, ProviderError> {
        let reply = crate::transport::request::typed(
            "skills.discover",
            self.inner.rpc().skills().discover(SkillsDiscoverRequest {
                project_paths: Some(vec![workspace]),
                ..Default::default()
            }),
        )
        .await
        .map_err(|error| {
            if error.rpc_code() == Some(-32601) {
                forge_provider_api::capability::UnsupportedCapability(
                    forge_provider_api::capability::ProviderFeature::SkillCatalog,
                )
                .into()
            } else {
                crate::error::sdk_failure(
                    ProviderOperation::SkillList,
                    ProviderFailureKind::Transport,
                    error,
                )
            }
        })?;
        Ok(reply
            .skills
            .into_iter()
            .map(|skill| {
                skill_definition(Skill {
                    name: skill.name,
                    description: skill.description,
                    enabled: skill.enabled,
                    user_invocable: skill.user_invocable,
                    path: skill.path,
                    source: skill.source,
                    argument_hint: skill.argument_hint,
                    ..Default::default()
                })
            })
            .collect())
    }

    pub async fn discover_mcp(&self, workspace: &str) -> Result<Vec<McpDefinition>, ProviderError> {
        let result: Result<Vec<McpDefinition>> = async {
            let discovery = crate::transport::request::typed(
                "mcp.discover",
                self.inner.rpc().mcp().discover(McpDiscoverRequest {
                    include_effective_source: Some(true),
                    working_directory: Some(workspace.to_owned()),
                }),
            )
            .await
            .context("discover configured Copilot MCP servers")?;
            let mut servers = discovery
                .servers
                .into_iter()
                .map(|server| McpDefinition {
                    scope: super::mcp::scope(&server.source),
                    source_path: None,
                    resource_id: None,
                    name: server.name,
                    enabled: server.enabled,
                    transport: match server.r#type {
                        Some(DiscoveredMcpServerType::Stdio) => McpTransportKind::Stdio,
                        Some(DiscoveredMcpServerType::Http) => McpTransportKind::Http,
                        Some(DiscoveredMcpServerType::Sse) => McpTransportKind::Sse,
                        _ => McpTransportKind::Unknown,
                    },
                    status: if server.enabled {
                        McpStatus::Loading
                    } else {
                        McpStatus::Disabled
                    },
                    status_detail: None,
                    token_count: None,
                    token_estimated: false,
                    tools: Vec::new(),
                    tool_error: None,
                })
                .collect::<Vec<_>>();
            servers.sort_by(|left, right| left.name.cmp(&right.name));
            Ok(servers)
        }
        .await;
        result.map_err(mcp_query_failure)
    }
    pub async fn fork(
        &self,
        session_id: String,
        checkpoint: Option<String>,
    ) -> Result<String, ProviderError> {
        let result: Result<String> = async {
            super::operation::dispatch_for(forge_provider_api::ProviderOperation::ThreadFork)?;
            Ok(crate::transport::request::typed(
                "sessions.fork",
                self.inner.rpc().sessions().fork(SessionsForkRequest {
                    name: None,
                    session_id: SessionId::new(session_id),
                    to_event_id: checkpoint,
                }),
            )
            .await
            .context("fork Copilot session")?
            .session_id
            .to_string())
        }
        .await;
        result.map_err(|error| {
            error.into_provider().unwrap_or_else(|error| {
                super::error::contextual_failure(
                    ProviderOperation::ThreadFork,
                    ProviderFailureKind::Transport,
                    error,
                )
            })
        })
    }

    /// Find the fork cut in a persisted snapshot of the exact native conversation.
    pub(super) async fn persisted_fork_cut(
        &self,
        session_id: &str,
        checkpoint: &CheckpointId,
    ) -> Result<Option<ForkCut>, ProviderError> {
        resolve_fork_cut(
            checkpoint,
            ProviderOperation::ThreadFork,
            |cursor| async move {
                crate::transport::request::typed(
                    "sessions.readPersistedEvents",
                    self.inner.rpc().sessions().read_persisted_events(
                        SessionsReadPersistedEventsRequest {
                            session_id: SessionId::new(session_id),
                            cursor,
                            direction: Some(EventsReadDirection::Forward),
                            max: Some(100),
                        },
                    ),
                )
                .await
                .map_err(|error| transport_failure(ProviderOperation::ThreadFork, error))
            },
        )
        .await
    }
}

impl CopilotSession {
    /// Find the fork cut in the exact live binding's durable event order.
    pub(super) async fn fork_cut(
        &self,
        checkpoint: &CheckpointId,
        operation: ProviderOperation,
    ) -> Result<Option<ForkCut>, ProviderError> {
        resolve_fork_cut(checkpoint, operation, |cursor| async move {
            crate::transport::request::typed(
                "session.eventLog.read",
                self.inner.rpc().event_log().read(EventLogReadRequest {
                    direction: Some(EventsReadDirection::Forward),
                    max: Some(100),
                    ..crate::transport::request::history_page(cursor)
                }),
            )
            .await
            .map(|page| EventsReadResult {
                cursor: page.cursor,
                cursor_status: page.cursor_status,
                has_more: page.has_more,
                events: page.events.into_iter().map(|entry| entry.event).collect(),
            })
            .map_err(|error| transport_failure(operation, error))
        })
        .await
    }

    pub(super) fn client(&self) -> CopilotClient {
        CopilotClient {
            inner: self.inner.client().clone(),
            generation: self.generation.clone(),
        }
    }

    /// Check whether a failure applies to this session's exact native client.
    pub fn belongs_to(&self, failed: &super::client_generation::FailedGeneration) -> bool {
        failed.matches(&self.generation)
    }

    /// Reject reuse of a cached binding whose shared client has failed.
    pub fn ensure_healthy(&self) -> Result<(), ProviderError> {
        self.generation.ensure_healthy()
    }

    /// Join local readers after client collection, without a dead transport detach RPC.
    pub async fn local_collect_after_client_stop(
        &self,
        proof: &super::client_generation::CollectedClient,
    ) -> Result<(), ProviderError> {
        if !self.belongs_to(proof.failed_generation()) {
            return Err(native_failure(
                forge_provider_api::error::ProviderOperation::TurnInterrupt,
                forge_provider_api::error::ProviderFailureKind::Rejected,
            ));
        }
        let intake = self.events.close().await;
        self.inner.stop_event_loop().await;
        intake
    }

    pub fn id(&self) -> String {
        self.inner.id().to_string()
    }
    pub fn workspace_path(&self) -> Option<&Path> {
        self.inner.workspace_path()
    }
    pub fn cwd(&self) -> &Path {
        self.inner.cwd()
    }
    pub async fn disconnect(&self) -> Result<(), ProviderError> {
        let intake = self.events.close().await;
        if self.generation.is_collected() {
            self.inner.stop_event_loop().await;
            return intake;
        }
        if self.events.client_stopped() {
            // A stopped transport is not proof that its process and resources were collected.
            // Keep cleanup ownership until the runtime supplies a CollectedClient witness.
            return match (intake, self.generation.ensure_healthy()) {
                (Err(primary), Err(cleanup)) => Err(forge_provider_runtime::error::with_cleanup(
                    primary,
                    vec![cleanup],
                )),
                (Ok(()), result) | (result, Ok(())) => result,
            };
        }
        let native =
            crate::transport::request::typed("session.disconnect", self.inner.disconnect())
                .await
                .map_err(|error| {
                    transport_failure(
                        forge_provider_api::error::ProviderOperation::TurnInterrupt,
                        error,
                    )
                });
        match (intake, native) {
            (Err(cause), Err(cleanup)) => Err(ProviderError::PreparationCleanup {
                cause: Box::new(cause),
                cleanup: Box::new(cleanup),
            }),
            (Err(error), _) | (_, Err(error)) => Err(error),
            (Ok(()), Ok(())) => Ok(()),
        }
    }

    /// Withdraw the identified accepted message if it is safe for the runtime to remove.
    pub(super) async fn withdraw_unanswered(
        &self,
        message: String,
        prompt: String,
    ) -> Result<Withdrawal, ProviderError> {
        let response = crate::transport::request::typed(
            "session.queue.withdrawMessage",
            self.inner
                .rpc()
                .queue()
                .withdraw_message(QueueWithdrawMessageRequest {
                    message_id: message,
                    expected_prompt: prompt,
                }),
        )
        .await;
        match response {
            Ok(response) => Ok(match (response.removed, response.interrupted) {
                (true, _) => Withdrawal::Removed,
                (false, true) => Withdrawal::Interrupted,
                (false, false) => Withdrawal::Refused,
            }),
            Err(error) if matches!(error.kind(), copilot_sdk::ErrorKind::Json) => {
                Err(super::error::native_failure(
                    ProviderOperation::TurnInterrupt,
                    ProviderFailureKind::Protocol,
                ))
            }
            Err(error) if error.rpc_code() == Some(-32601) => Ok(Withdrawal::Refused),
            Err(error) => Err(transport_failure(
                forge_provider_api::ProviderOperation::TurnInterrupt,
                error,
            )),
        }
    }

    /// Interrupt foreground generation while preserving independently owned shell tasks.
    pub async fn abort(&self) -> Result<(), ProviderError> {
        self.ensure_healthy()?;
        let result = crate::transport::request::typed(
            "session.abort",
            self.inner.rpc().abort(AbortRequest::default()),
        )
        .await
        .map_err(|error| {
            ProviderError::from_failure(
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderFailureKind::Transport,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Interruption,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                super::error::sdk_message(&error).map(str::to_owned),
            )
        })?;
        if !result.success {
            return Err(ProviderError::from_failure(
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderFailureKind::Rejected,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Interruption,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
                result.error,
            ));
        }
        Ok(())
    }

    /// Read the current session-wide list without blocking the prompt event loop.
    pub async fn get_todos(&self) -> Result<Vec<forge_provider_api::Todo>, ProviderError> {
        self.ensure_healthy()?;
        let operation = ProviderOperation::GetTodos;
        let snapshot = super::operation::wait(crate::transport::request::typed(
            "session.plan.readSqlTodosWithDependencies",
            self.inner.rpc().plan().read_sql_todos_with_dependencies(),
        ))
        .await?
        .map_err(|error| transport_failure(operation, error))?;
        crate::events::decode::todos(snapshot.rows)
            .ok_or_else(|| native_failure(operation, ProviderFailureKind::Protocol))
    }

    /// Inspect native tasks before allowing a destructive SDK refresh of the binding.
    pub async fn terminal_snapshot(
        &self,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let tasks = self.native_terminal_tasks().await?;
        let inventory =
            crate::task::parse_snapshot(tasks.tasks.iter().map(crate::transport::wire::fields))
                .map_err(|error| {
                    forge_provider_api::ProviderFailure::terminal_inventory(
                        forge_provider_api::ProviderOperation::TerminalList,
                        error,
                    )
                })?;
        Ok(inventory)
    }

    /// Refresh native liveness before reading task rows for display or cancellation.
    async fn native_terminal_tasks(&self) -> Result<TaskList, ProviderError> {
        self.ensure_healthy()?;
        crate::transport::request::typed(
            "session.tasks.refresh",
            self.inner.rpc().tasks().refresh(),
        )
        .await
        .map_err(|error| {
            transport_failure(forge_provider_api::ProviderOperation::TerminalList, error)
        })?;
        crate::transport::request::typed("session.tasks.list", self.inner.rpc().tasks().list())
            .await
            .map_err(|error| {
                transport_failure(forge_provider_api::ProviderOperation::TerminalList, error)
            })
    }

    /// Stop every detached shell before closing the entire binding.
    pub async fn terminate_all(&self) -> Result<(), ProviderError> {
        let tasks = self.native_terminal_tasks().await?;
        let identities = crate::task::copilot_task_identities(
            tasks.tasks.iter().map(crate::transport::wire::fields),
        )
        .map_err(|error| {
            forge_provider_api::ProviderFailure::terminal_inventory(
                forge_provider_api::ProviderOperation::TerminalTerminate,
                error,
            )
        })?;
        for id in identities {
            self.terminate_terminal(id.as_str()).await?;
        }
        Ok(())
    }

    /// Report whether this binding belongs to a stopped native process.
    pub fn client_stopped(&self) -> bool {
        self.events.client_stopped()
    }
    /// Get positive collection proof for this exact SDK process, without treating failure as stop.
    pub fn client_collected(&self) -> bool {
        self.generation.is_collected()
    }

    pub async fn set_model(
        &self,
        model: &str,
        effort: Option<String>,
        context: Option<&str>,
    ) -> Result<(), ProviderError> {
        crate::transport::request::typed(
            "session.model.switchTo",
            self.inner
                .set_model(model, Some(model_options(effort, context)?)),
        )
        .await
        .map(|_| ())
        .map_err(|error| {
            transport_failure(
                forge_provider_api::error::ProviderOperation::ThreadConfigure,
                error,
            )
        })
    }

    /// Confirm that an idle configuration update applied instead of accepting a queued switch.
    pub async fn set_model_confirmed(
        &self,
        model: &str,
        effort: Option<String>,
        context: Option<&str>,
    ) -> Result<(), ProviderError> {
        let options = model_options(effort, context)?;
        let result = crate::transport::request::typed(
            "session.model.switchTo",
            self.inner.rpc().model().switch_to(ModelSwitchToRequest {
                model_id: model.to_owned(),
                reasoning_effort: options.reasoning_effort,
                reasoning_summary: options.reasoning_summary,
                context_tier: options.context_tier,
                ..Default::default()
            }),
        )
        .await
        .map_err(|error| {
            transport_failure(
                forge_provider_api::ProviderOperation::ThreadConfigure,
                error,
            )
        })?;
        confirm_model_switch(model, &result)
    }
    pub async fn skills(&self) -> Result<Vec<SkillDefinition>, ProviderError> {
        let result: Result<Vec<SkillDefinition>> = async {
            let skill_list = crate::transport::request::typed(
                "session.skills.list",
                self.inner.rpc().skills().list(),
            )
            .await
            .context("list Copilot skills")?;
            Ok(skill_list
                .skills
                .into_iter()
                .map(skill_definition)
                .collect())
        }
        .await;
        result.map_err(|error| {
            contextual_transport_failure(
                forge_provider_api::error::ProviderOperation::TurnStart,
                error,
            )
        })
    }
    /// Read one native context snapshot, falling back to aggregate accounting on older runtimes.
    pub(super) async fn inspect_context(
        &self,
        context: &forge_provider_api::OperationContext,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        self.ensure_healthy()?;
        let rpc = self.inner.rpc();
        let metadata = rpc.metadata();
        tokio::select! {
            biased;
            interruption = context.interrupted() => Err(interruption.failure(
                OPERATION,
                ProviderPhase::Observation,
                FailureDisposition::Unchanged,
            )),
            result = async {
                match crate::transport::request::typed(
                    "session.metadata.getContextAttribution",
                    metadata.get_context_attribution(),
                )
                .await
                {
                    Ok(reply) => {
                        if let Some(report) = reply.context_attribution {
                            return decode_context_attribution(report);
                        }
                    }
                    Err(error) if error.rpc_code() == Some(-32601) => {}
                    Err(error) => return Err(transport_failure(OPERATION, error)),
                }
                self.inspect_aggregate_context(context).await
            } => result,
        }
    }

    /// Read aggregate accounting with the remaining budget of the original inspection.
    async fn inspect_aggregate_context(
        &self,
        context: &forge_provider_api::OperationContext,
    ) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
        const OPERATION: ProviderOperation = ProviderOperation::Inspect;
        context.check_admission(OPERATION)?;
        let reply = crate::transport::request::typed(
            "session.metadata.contextInfo",
            self.inner
                .rpc()
                .metadata()
                .context_info(MetadataContextInfoRequest {
                    resolve_output_token_limit: None,
                    output_token_limit: 0,
                    prompt_token_limit: 0,
                    provider_id: None,
                    selected_model: None,
                }),
        )
        .await;
        match reply {
            Ok(reply) => reply
                .context_info
                .map(normalize_aggregate_context)
                .transpose(),
            Err(error) if error.rpc_code() == Some(-32601) => Ok(None),
            Err(error) => Err(transport_failure(OPERATION, error)),
        }
    }

    /// Load tools and optional context attribution for one expanded server.
    pub(super) async fn mcp_details(&self, row: &mut McpDefinition) {
        let rpc = self.inner.rpc();
        let mcp = rpc.mcp();
        let metadata = rpc.metadata();
        let (tools, attribution) = tokio::join!(
            crate::transport::request::typed(
                "session.mcp.listTools",
                mcp.list_tools(McpListToolsRequest {
                    server_name: row.name.clone()
                })
            ),
            crate::transport::request::typed(
                "session.metadata.getContextAttribution",
                metadata.get_context_attribution(),
            )
        );
        row.token_count = attribution
            .ok()
            .and_then(|reply| reply.context_attribution)
            .and_then(|attribution| {
                attribution
                    .entries
                    .into_iter()
                    .find(|entry| {
                        entry.kind == "mcpServer"
                            && entry.id.strip_prefix("mcpServer:").unwrap_or(&entry.label)
                                == row.name
                    })
                    .map(|entry| entry.tokens.max(0) as u64)
            });
        match tools {
            Ok(result) => {
                row.tools = result
                    .tools
                    .into_iter()
                    .map(|tool| McpToolDefinition {
                        name: tool.name,
                        description: tool.description,
                    })
                    .collect()
            }
            Err(error) => {
                row.tool_error = super::mcp::rpc_error_detail(&error).or_else(|| {
                    forge_provider_api::SanitizedMessage::mcp_detail(&error.kind().to_string())
                })
            }
        }
    }
    pub async fn terminate_terminal(&self, id: &str) -> Result<(), ProviderError> {
        let result: Result<()> = async {
            let inventory = self.native_terminal_tasks().await?;
            let identities = crate::task::copilot_task_identities(
                inventory.tasks.iter().map(crate::transport::wire::fields),
            )
            .map_err(|error| {
                ProviderError::from(forge_provider_api::ProviderFailure::terminal_inventory(
                    forge_provider_api::ProviderOperation::TerminalTerminate,
                    error,
                ))
            })?;
            crate::failure::ensure!(
                identities.iter().any(|terminal| terminal.as_str() == id),
                "Background terminal is no longer running"
            );
            super::operation::dispatch_for(
                forge_provider_api::ProviderOperation::TerminalTerminate,
            )?;
            let result = crate::transport::request::typed(
                "session.tasks.cancel",
                self.inner
                    .rpc()
                    .tasks()
                    .cancel(copilot_sdk::rpc::TasksCancelRequest { id: id.into() }),
            )
            .await?;
            crate::failure::ensure!(
                result.cancelled,
                "Background terminal could not be cancelled"
            );

            Ok(())
        }
        .await;
        result.map_err(|error| {
            error.into_provider().unwrap_or_else(|error| {
                contextual_transport_failure(
                    forge_provider_api::ProviderOperation::TerminalTerminate,
                    error,
                )
            })
        })
    }
    /// Capture a durable event anchor before sending, independently of process-local cursors.
    pub async fn delivery_boundary(&self) -> Result<(String, Option<String>), ProviderError> {
        let tail = crate::transport::request::typed(
            "session.eventLog.tail",
            self.inner.rpc().event_log().tail(),
        )
        .await
        .map_err(|error| {
            transport_failure(forge_provider_api::ProviderOperation::TurnStart, error)
        })?;
        let history = crate::transport::request::typed(
            "session.eventLog.read",
            self.inner.rpc().event_log().read(EventLogReadRequest {
                view: None,
                agent_ids: None,
                direction: Some(EventsReadDirection::Backward),
                include_ephemeral: Some(false),
                cursor: None,
                agent_scope: Some(EventsAgentScope::Primary),
                types: None,
                max: Some(1),
                wait_ms: Some(0),
            }),
        )
        .await
        .map_err(|error| {
            transport_failure(forge_provider_api::ProviderOperation::TurnStart, error)
        })?;
        if history.cursor_status != EventsCursorStatus::Ok {
            return Err(native_failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Protocol,
            ));
        }
        Ok((
            tail.cursor,
            history.events.last().map(|event| event.event.id.clone()),
        ))
    }

    pub async fn rewind(
        &self,
        target: super::turn::CopilotRetraction,
    ) -> Result<(), ProviderError> {
        let result: Result<()> = async {
            let super::turn::CopilotRetraction {
                mut cursor,
                event_id,
                message_id,
                boundary,
            } = target;
            let mut found = false;
            let mut last_event = None;
            let mut seen = HashSet::new();
            loop {
                let history = crate::transport::request::typed(
                    "session.eventLog.read",
                    self.inner.rpc().event_log().read(EventLogReadRequest {
                        view: None,
                        agent_ids: None,
                        direction: None,
                        include_ephemeral: Some(false),
                        cursor: Some(cursor.clone()),
                        agent_scope: Some(EventsAgentScope::Primary),
                        types: None,
                        max: Some(100),
                        wait_ms: Some(0),
                    }),
                )
                .await
                .context("check exact cancelled input before native truncation")?;
                crate::failure::ensure!(
                    history.cursor_status == EventsCursorStatus::Ok,
                    "Copilot retraction boundary expired"
                );
                for event in history.events.into_iter().map(|entry| entry.event) {
                    last_event = Some(event.id.clone());
                    if event.agent_id.is_some() || event.event_type != "user.message" {
                        continue;
                    }
                    crate::failure::ensure!(
                        !found
                            && event.id == event_id
                            && crate::transport::wire::fields::<crate::transport::wire::Identity>(
                                &event.data
                            )
                            .message_id
                                == Some(message_id.as_str()),
                        "Copilot retraction would remove another input"
                    );
                    found = true;
                }
                if !history.has_more {
                    break;
                }
                crate::failure::ensure!(
                    history.cursor != cursor && seen.insert(history.cursor.clone()),
                    "Copilot history cursor did not advance"
                );
                cursor = history.cursor;
            }
            crate::failure::ensure!(
                found && last_event.as_deref() == Some(boundary.as_str()),
                "Copilot retraction history boundary changed"
            );
            super::operation::dispatch_for(forge_provider_api::ProviderOperation::InputRetract)?;
            let result = crate::transport::request::typed(
                "session.history.truncate",
                self.inner
                    .rpc()
                    .history()
                    .truncate(HistoryTruncateRequest { event_id }),
            )
            .await
            .context("rewind output-free Copilot turn")?;
            crate::failure::ensure!(
                result.events_removed > 0,
                "Copilot rewind removed no history events"
            );

            Ok(())
        }
        .await;
        result.map_err(|error| {
            error.into_provider().unwrap_or_else(|error| {
                contextual_transport_failure(
                    forge_provider_api::ProviderOperation::InputRetract,
                    error,
                )
            })
        })
    }
    /// Truncate native history so it ends at the requested turn checkpoint.
    ///
    /// Copilot checkpoints name a turn's terminal event. The first primary `user.message` after
    /// it begins the discarded suffix; when none exists, history already ends there and a repeated
    /// rewind succeeds without mutation.
    pub async fn rewind_after(&self, after: Option<&str>) -> Result<(), ProviderError> {
        const OPERATION: forge_provider_api::ProviderOperation =
            forge_provider_api::ProviderOperation::ThreadRewind;
        let Some(event_id) = self.first_input_after(after).await? else {
            return Ok(());
        };
        super::operation::dispatch_for(OPERATION)?;
        let result = crate::transport::request::typed(
            "session.history.truncate",
            self.inner
                .rpc()
                .history()
                .truncate(HistoryTruncateRequest { event_id }),
        )
        .await;
        if result.is_err() || self.first_input_after(after).await?.is_some() {
            return Err(ProviderError::from_failure(
                forge_provider_api::ProviderFailure::new(OPERATION, ProviderFailureKind::Transport)
                    .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain),
                result
                    .as_ref()
                    .err()
                    .and_then(super::error::sdk_message)
                    .map(str::to_owned),
            ));
        }
        Ok(())
    }

    /// Find the first primary input after a checkpoint, rejecting a checkpoint absent from history.
    async fn first_input_after(
        &self,
        after: Option<&str>,
    ) -> Result<Option<String>, ProviderError> {
        const OPERATION: forge_provider_api::ProviderOperation =
            forge_provider_api::ProviderOperation::ThreadRewind;
        let transport = || {
            native_failure(
                OPERATION,
                forge_provider_api::ProviderFailureKind::Transport,
            )
        };
        let mut cursor = None;
        let mut past_checkpoint = after.is_none();
        let mut seen = HashSet::new();
        loop {
            let history = crate::transport::request::typed(
                "session.eventLog.read",
                self.inner.rpc().event_log().read(EventLogReadRequest {
                    view: None,
                    agent_ids: None,
                    direction: Some(EventsReadDirection::Forward),
                    include_ephemeral: Some(false),
                    cursor: cursor.clone(),
                    agent_scope: Some(EventsAgentScope::Primary),
                    types: None,
                    max: Some(100),
                    wait_ms: Some(0),
                }),
            )
            .await
            .map_err(|error| transport_failure(OPERATION, error))?;
            if history.cursor_status != EventsCursorStatus::Ok {
                return Err(transport());
            }
            for event in history.events.into_iter().map(|entry| entry.event) {
                if !past_checkpoint {
                    past_checkpoint = Some(event.id.as_str()) == after;
                    continue;
                }
                if event.agent_id.is_none() && event.event_type == "user.message" {
                    return Ok(Some(event.id));
                }
            }
            if !history.has_more {
                break;
            }
            if !seen.insert(history.cursor.clone()) {
                return Err(transport());
            }
            cursor = Some(history.cursor);
        }
        if past_checkpoint {
            Ok(None)
        } else {
            Err(native_failure(
                OPERATION,
                forge_provider_api::ProviderFailureKind::Rejected,
            ))
        }
    }

    /// Compact native history and report the outcome under the Harness thread that owns it.
    ///
    /// `thread_id` is the owner's Harness thread, not the native session identity, because the
    /// host settles the attempt only for the conversation it addressed. A JSON-RPC error answer
    /// is the CLI declining or failing the request, such as "Nothing to compact.", so it returns
    /// as a failed compaction carrying the CLI's own words rather than as a transport failure.
    pub async fn compact(
        &self,
        id: String,
        thread_id: &forge_provider_api::ThreadId,
    ) -> Result<Compaction, ProviderError> {
        const OPERATION: forge_provider_api::ProviderOperation =
            forge_provider_api::ProviderOperation::ThreadCompact;
        super::operation::dispatch_for(OPERATION)?;
        let compaction = |state, result| Compaction {
            id: id.clone(),
            thread_id: thread_id.as_str().into(),
            state,
            manual: true,
            started_at_ms: None,
            completed_at_ms: None,
            result,
        };
        match crate::transport::request::typed(
            "session.history.compact",
            self.inner.rpc().history().compact(),
        )
        .await
        {
            Ok(native) => Ok(compaction(
                if native.success {
                    CompactionState::Completed
                } else {
                    CompactionState::Failed
                },
                native_compaction_result(native),
            )),
            Err(error) if error.rpc_code().is_some() => Ok(compaction(
                CompactionState::Failed,
                forge_provider_api::compaction::CompactionResult {
                    error: Some(forge_provider_api::ProviderFailure::new(
                        OPERATION,
                        forge_provider_api::ProviderFailureKind::Rejected,
                    )),
                    provider_explanation: super::error::sdk_message(&error).and_then(|reason| {
                        forge_provider_api::SanitizedMessage::new(reason.trim()).ok()
                    }),
                    ..Default::default()
                },
            )),
            Err(error) => Err(transport_failure(OPERATION, error)),
        }
    }

    pub async fn reconcile_skills(
        &self,
        overrides: &std::collections::BTreeMap<String, bool>,
    ) -> Result<(), ProviderError> {
        let result: Result<()> = super::operation::wait(async {
            let rpc = self.inner.rpc();
            let skills = rpc.skills();
            let loaded = crate::transport::request::typed("session.skills.list", skills.list())
                .await
                .context("inspect Copilot skill overrides")?;
            for skill in &loaded.skills {
                let Some(&enabled) = overrides.get(&skill.name) else {
                    continue;
                };
                if enabled == skill.enabled {
                    continue;
                }
                if enabled {
                    crate::transport::request::typed(
                        "session.skills.enable",
                        skills.enable(SkillsEnableRequest { name: skill.name.clone() }),
                    )
                    .await
                    .context("enable Copilot skill")?;
                } else {
                    crate::transport::request::typed(
                        "session.skills.disable",
                        skills.disable(SkillsDisableRequest { name: skill.name.clone() }),
                    )
                    .await
                    .context("disable Copilot skill")?;
                }
            }
            let verified = crate::transport::request::typed("session.skills.list", skills.list())
                .await
                .context("verify Copilot skill overrides")?;
            for (name, enabled) in overrides {
                if !loaded.skills.iter().any(|skill| skill.name == *name) {
                    continue;
                }
                let observed = verified
                    .skills
                    .iter()
                    .any(|skill| skill.name == *name && skill.enabled);
                crate::failure::ensure!(
                    observed == *enabled,
                    "Copilot did not apply skill override for {name}"
                );
            }
            Ok(())
        })
        .await
        .context("Copilot skill verification timed out")
        .and_then(|result| result);
        result.map_err(|error| {
            contextual_transport_failure(
                forge_provider_api::error::ProviderOperation::TurnStart,
                error,
            )
        })
    }
}

/// Admit only an authoritative applied acknowledgement for the requested model.
fn confirm_model_switch(model: &str, result: &ModelSwitchToResult) -> Result<(), ProviderError> {
    if let Some(message) = &result.persistence_error {
        return Err(ProviderError::from_failure(
            forge_provider_api::ProviderFailure::new(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Runtime,
            ),
            Some(message.clone()),
        ));
    }
    if result.status.as_deref() != Some("applied")
        || result.deferred == Some(true)
        || result.model_id.as_deref() != Some(model)
    {
        return Err(ProviderError::from_failure(
            forge_provider_api::ProviderFailure::new(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Protocol,
            ),
            result.message.clone(),
        ));
    }
    Ok(())
}

pub fn model_options(
    reasoning_effort: Option<String>,
    context_window: Option<&str>,
) -> Result<SetModelOptions, ProviderError> {
    let mut options = SetModelOptions::default().with_reasoning_summary(ReasoningSummary::Concise);
    if let Some(reasoning_effort) = reasoning_effort {
        options = options.with_reasoning_effort(reasoning_effort);
    }
    let context_tier = match context_window {
        None | Some("default") => ContextTier::Default,
        Some("long_context") => ContextTier::LongContext,
        Some(_) => {
            return Err(forge_provider_api::capability::UnsupportedCapability(
                forge_provider_api::capability::ProviderFeature::ContextWindowSelection,
            )
            .into());
        }
    };
    options = options.with_context_tier(context_tier);
    Ok(options)
}

/// Retain the native cause before replacing it with the provider's sanitized transport category.
/// Map one detailed native report to shared categories and source attribution.
fn decode_context_attribution(
    report: MetadataContextAttributionResultContextAttribution,
) -> Result<Option<forge_provider_api::context::ContextBreakdown>, ProviderError> {
    use ContextCategoryKind::{Free, Reserved, Used};
    use ContextSection::{
        Conversation, CustomInstructions, McpTools, Other, SystemPrompt, SystemTools,
    };

    let usage = copilot_context_window(report.total_tokens, report.limit)?;
    let report_categories = report.categories;
    let mut categories = copilot_context_categories([
        (
            Conversation,
            "Conversation",
            Used,
            report_categories.messages,
        ),
        (
            SystemPrompt,
            "System prompt",
            Used,
            report_categories.system_prompt,
        ),
        (
            CustomInstructions,
            "Custom instructions",
            Used,
            report_categories.custom_instructions,
        ),
        (
            SystemTools,
            "System tools",
            Used,
            report_categories.system_tools,
        ),
        (McpTools, "MCP tools", Used, report_categories.mcp_tools),
        (Other, "Buffer", Reserved, report_categories.buffer),
        (Other, "Free space", Free, report_categories.free_space),
    ])?;
    attach_copilot_context_entries(&mut categories, &report.entries)?;
    Ok(Some(ContextBreakdown { usage, categories }))
}

fn normalize_aggregate_context(
    report: MetadataContextInfoResultContextInfo,
) -> Result<ContextBreakdown, ProviderError> {
    use ContextCategoryKind::{Reserved, Used};
    use ContextSection::{Conversation, McpTools, Other, System, SystemTools};

    let usage = copilot_context_window(report.total_tokens, report.limit)?;
    let system_tools = report
        .tool_definitions_tokens
        .checked_sub(report.mcp_tools_tokens)
        .ok_or_else(copilot_context_error)?;
    let categories = copilot_context_categories([
        (
            Conversation,
            "Conversation",
            Used,
            report.conversation_tokens,
        ),
        (System, "System", Used, report.system_tokens),
        (SystemTools, "System tools", Used, system_tools),
        (McpTools, "MCP tools", Used, report.mcp_tools_tokens),
        (Other, "Buffer", Reserved, report.buffer_tokens),
    ])?;
    Ok(ContextBreakdown { usage, categories })
}

fn copilot_context_window(total: i64, limit: i64) -> Result<ContextUsage, ProviderError> {
    let total = u64::try_from(total).map_err(|_| copilot_context_error())?;
    let limit = u64::try_from(limit).map_err(|_| copilot_context_error())?;
    ContextUsage::reported(total, limit).ok_or_else(copilot_context_error)
}

fn copilot_context_error() -> ProviderError {
    native_failure(ProviderOperation::Inspect, ProviderFailureKind::Protocol)
}

fn copilot_context_categories(
    categories: impl IntoIterator<Item = (ContextSection, &'static str, ContextCategoryKind, i64)>,
) -> Result<Vec<ContextCategory>, ProviderError> {
    categories
        .into_iter()
        .map(|(section, label, kind, tokens)| {
            Ok(ContextCategory {
                section,
                label: label.to_owned(),
                kind,
                tokens: u64::try_from(tokens).map_err(|_| copilot_context_error())?,
                entries: Vec::new(),
            })
        })
        .collect()
}

type NativeContextEntry = MetadataContextAttributionResultContextAttributionEntriesItem;

fn attach_copilot_context_entries(
    categories: &mut Vec<ContextCategory>,
    entries: &[NativeContextEntry],
) -> Result<(), ProviderError> {
    let ids: HashSet<_> = entries.iter().map(|entry| entry.id.as_str()).collect();
    if ids.len() != entries.len() {
        return Err(copilot_context_error());
    }
    let mut children: HashMap<&str, Vec<&NativeContextEntry>> = HashMap::new();
    let mut roots = Vec::new();
    for entry in entries {
        match entry
            .parent_id
            .as_deref()
            .filter(|parent| ids.contains(parent))
        {
            Some(parent) => children.entry(parent).or_default().push(entry),
            None => roots.push(entry),
        }
    }
    let mut skills = Vec::new();
    let mut other = Vec::new();
    for root in roots {
        let section = match root.kind.as_str() {
            "tool" | "subagent" => ContextSection::Conversation,
            "system" => ContextSection::SystemPrompt,
            "toolDefinition" => ContextSection::SystemTools,
            "mcpServer" => ContextSection::McpTools,
            "skill" => ContextSection::Skills,
            _ => ContextSection::Other,
        };
        let entry = copilot_context_entry(root, &mut children);
        match section {
            ContextSection::Skills => skills.push(entry),
            ContextSection::Other => other.push(entry),
            _ => categories
                .iter_mut()
                .find(|category| category.section == section)
                .expect("Copilot rich report always contains the measured section")
                .entries
                .push(entry),
        }
    }
    if !children.is_empty() {
        return Err(copilot_context_error());
    }
    for (section, label, entries) in [
        (ContextSection::Skills, "Skills", skills),
        (ContextSection::Other, "Native attribution", other),
    ] {
        if !entries.is_empty() {
            // Source attribution can overlap the measured buckets, so it cannot form a subtotal.
            categories.push(ContextCategory {
                section,
                label: label.to_owned(),
                kind: ContextCategoryKind::Unknown,
                tokens: 0,
                entries,
            });
        }
    }
    Ok(())
}

fn copilot_context_entry<'a>(
    entry: &'a NativeContextEntry,
    children: &mut HashMap<&'a str, Vec<&'a NativeContextEntry>>,
) -> ContextEntry {
    let tokens = u64::try_from(entry.tokens).ok();
    let source = match entry.kind.as_str() {
        "skill" => ContextSource::Skill,
        "mcpServer" => ContextSource::McpServer {
            name: entry
                .id
                .strip_prefix("mcpServer:")
                .unwrap_or(&entry.label)
                .to_owned(),
        },
        _ => ContextSource::Other,
    };
    ContextEntry {
        source,
        label: if entry.kind == "skill" {
            entry
                .id
                .strip_prefix("skill:")
                .unwrap_or(&entry.label)
                .to_owned()
        } else {
            entry.label.clone()
        },
        path: entry
            .attributes
            .as_ref()
            .and_then(|attributes| attributes.get("path"))
            .cloned(),
        tokens,
        presence: if tokens.is_some_and(|tokens| tokens > 0) {
            ContextPresence::Attributed
        } else {
            ContextPresence::Unknown
        },
        entries: children
            .remove(entry.id.as_str())
            .into_iter()
            .flatten()
            .map(|child| copilot_context_entry(child, children))
            .collect(),
    }
}

fn native_compaction_result(
    native: HistoryCompactResult,
) -> forge_provider_api::compaction::CompactionResult {
    let count = |value: i64| u64::try_from(value).ok();
    forge_provider_api::compaction::CompactionResult {
        summary_content: native.summary_content,
        tokens_removed: count(native.tokens_removed),
        messages_removed: count(native.messages_removed),
        context_window: native.context_window.map(|context| {
            forge_provider_api::compaction::CompactionContext {
                current_tokens: count(context.current_tokens),
                token_limit: count(context.token_limit),
                messages_length: count(context.messages_length),
                conversation_tokens: context.conversation_tokens.and_then(count),
                system_tokens: context.system_tokens.and_then(count),
                tool_definitions_tokens: context.tool_definitions_tokens.and_then(count),
            }
        }),
        error: (!native.success).then(|| {
            forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::ThreadCompact,
                forge_provider_api::ProviderFailureKind::Unknown,
            )
        }),
        ..Default::default()
    }
}

fn mcp_query_failure(error: crate::CopilotError) -> ProviderError {
    contextual_transport_failure(ProviderOperation::McpList, error)
}

async fn resolve_fork_cut<F>(
    checkpoint: &CheckpointId,
    operation: ProviderOperation,
    mut read_page: impl FnMut(Option<String>) -> F,
) -> Result<Option<ForkCut>, ProviderError>
where
    F: Future<Output = Result<EventsReadResult, ProviderError>> + Send,
{
    let mut cursor = None;
    let mut cursors = HashSet::new();
    let mut found = false;
    loop {
        let page = read_page(cursor).await?;
        if page.cursor_status != EventsCursorStatus::Ok {
            return Err(native_failure(
                operation,
                ProviderFailureKind::HistoryConflict,
            ));
        }
        for event in page
            .events
            .into_iter()
            .filter(|event| event.ephemeral != Some(true))
        {
            if found {
                if event.id == checkpoint.as_str() {
                    return Err(native_failure(
                        operation,
                        ProviderFailureKind::HistoryConflict,
                    ));
                }
                let successor = CheckpointId::new(event.id)
                    .map_err(|_| native_failure(operation, ProviderFailureKind::Protocol))?;
                return Ok(Some(ForkCut::Before(successor)));
            }
            found = event.agent_id.is_none() && event.id == checkpoint.as_str();
        }
        if !page.has_more {
            return Ok(found.then_some(ForkCut::Tip));
        }
        if !cursors.insert(page.cursor.clone()) {
            return Err(native_failure(
                operation,
                ProviderFailureKind::HistoryConflict,
            ));
        }
        cursor = Some(page.cursor);
    }
}

/// Extract native messages through the context attached to a typed SDK error.
fn contextual_transport_failure(
    operation: ProviderOperation,
    error: crate::CopilotError,
) -> ProviderError {
    super::error::contextual_failure(operation, ProviderFailureKind::Transport, error)
}

/// Preserve SDK transport diagnostics without including structured response data.
fn transport_failure(
    operation: forge_provider_api::ProviderOperation,
    error: copilot_sdk::Error,
) -> ProviderError {
    super::error::sdk_failure(operation, ProviderFailureKind::Transport, error)
}

fn native_failure(
    operation: forge_provider_api::error::ProviderOperation,
    kind: forge_provider_api::error::ProviderFailureKind,
) -> ProviderError {
    ProviderError::from(forge_provider_api::ProviderFailure::new(operation, kind))
}

#[cfg(test)]
mod tests {
    use super::*;
    /// Keep the native reason for a failed model switch without changing the rejection category.
    #[test]
    fn provider_error_message_model_switch() {
        let mut reply = ModelSwitchToResult {
            message: Some("No applicable model".into()),
            ..ModelSwitchToResult::default()
        };
        let error = confirm_model_switch("model", &reply).unwrap_err();
        assert_eq!(error.message(), Some("No applicable model"));
        assert_eq!(
            error.primary_failure().unwrap().kind(),
            ProviderFailureKind::Protocol
        );
        reply.persistence_error = Some("Settings could not be saved".into());
        let error = confirm_model_switch("model", &reply).unwrap_err();
        assert_eq!(error.message(), Some("Settings could not be saved"));
        assert_eq!(
            error.primary_failure().unwrap().kind(),
            ProviderFailureKind::Runtime
        );
    }
}
