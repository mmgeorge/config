use super::request::SdkRequest;
use anyhow::{Context, Result};
use forge_provider_api::catalog::{McpDefinition, McpStatus, McpToolDefinition, SkillDefinition};
use forge_provider_api::context::{
    ContextBreakdown, ContextCategory, ContextCategoryKind, ContextEntry, ContextPresence,
    ContextSection, ContextSource, ContextUsage,
};
use forge_provider_api::input::MessageInput;
use forge_provider_api::submission::InputReceipt;
use forge_provider_api::{
    CheckpointId, Compaction, CompactionState, FailureDisposition, ProviderError,
    ProviderFailureKind, ProviderModel, ProviderOperation, ProviderPhase,
};
use github_copilot_sdk::rpc::*;
use github_copilot_sdk::session_events::ReasoningSummary;
use github_copilot_sdk::types::ContextTier;
use github_copilot_sdk::{DeliveryMode, SessionId, SetModelOptions};
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::Path;
use std::sync::Arc;

#[derive(Clone)]
pub struct CopilotClient {
    pub(crate) inner: github_copilot_sdk::Client,
    pub(crate) generation: super::client_generation::ClientGeneration,
}

pub struct CopilotSession {
    pub(crate) inner: Arc<github_copilot_sdk::session::Session>,
    pub(crate) events: super::intake::SessionIntake,
    pub(crate) generation: super::client_generation::ClientGeneration,
    /// Set while selected MCP servers are still starting, so accepted input must release the load.
    pub(crate) mcp_loading: std::sync::atomic::AtomicBool,
    pub(crate) instructions: Arc<std::sync::Mutex<crate::instructions::InstructionTracker>>,
    pub(super) disabled_instruction_sources: BTreeSet<String>,
}

pub struct SkillSelection {
    pub name: String,
    pub enabled: bool,
}

#[derive(Debug, Eq, PartialEq)]
pub(crate) enum SubmissionReconciliation {
    Found(String),
    NotFound,
    Ambiguous,
    ContentMismatch,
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

impl CopilotClient {
    /// Bind a native transport to its single shared health generation.
    pub(super) fn new(
        inner: github_copilot_sdk::Client,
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

    /// Fence an unexposed transport rejected during runtime initialization.
    pub(crate) fn force_stop(&self) {
        self.inner.force_stop();
    }

    /// Collect the SDK runtime before marking its shared generation unavailable.
    pub(crate) async fn stop(&self) -> Result<(), github_copilot_sdk::StopErrors> {
        self.inner.stop().trace_request("sdk.stop").await?;
        self.generation.mark_stopped();
        Ok(())
    }

    /// Inject fixture transport loss into every session using this client.
    #[cfg(test)]
    pub(crate) fn fail_generation(
        &self,
        failure: forge_provider_api::lifecycle::ObservationFailure,
    ) {
        self.generation.fail(failure);
    }

    /// Reject session reuse after any reader has lost this shared transport.
    pub(crate) fn ensure_healthy(&self) -> Result<(), ProviderError> {
        self.generation.ensure_healthy()
    }

    pub async fn models(&self) -> Result<Vec<ProviderModel>, ProviderError> {
        let result: Result<Vec<ProviderModel>> = async {
            let models = self
                .inner
                .list_models()
                .trace_request("models.list")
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
            tracing::error!(target: "forge::provider", event_name = "provider.catalog.failed",
                provider = "copilot", operation = "model_list", error = %format_args!("{error:#}"));
            native_failure(
                forge_provider_api::error::ProviderOperation::TurnStart,
                forge_provider_api::error::ProviderFailureKind::Transport,
            )
        })
    }
    pub async fn discover_mcp(&self, workspace: &str) -> Result<Vec<McpDefinition>, ProviderError> {
        let result: Result<Vec<McpDefinition>> = async {
            let discovery = self
                .inner
                .rpc()
                .mcp()
                .discover(McpDiscoverRequest {
                    include_effective_source: Some(true),
                    working_directory: Some(workspace.to_owned()),
                })
                .trace_request("mcp.discover")
                .await
                .context("discover configured Copilot MCP servers")?;
            let mut servers = discovery
                .servers
                .into_iter()
                .map(|server| McpDefinition {
                    scope: None,
                    source_path: None,
                    resource_id: None,
                    name: server.name,
                    enabled: server.enabled,
                    transport: server
                        .r#type
                        .and_then(|transport| serde_json::to_value(transport).ok())
                        .and_then(|transport| transport.as_str().map(str::to_owned))
                        .map(|transport| match transport.as_str() {
                            "stdio" => forge_provider_api::catalog::McpTransportKind::Stdio,
                            "http" => forge_provider_api::catalog::McpTransportKind::Http,
                            "sse" => forge_provider_api::catalog::McpTransportKind::Sse,
                            _ => forge_provider_api::catalog::McpTransportKind::Unknown,
                        })
                        .unwrap_or(forge_provider_api::catalog::McpTransportKind::Unknown),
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
            Ok(self
                .inner
                .rpc()
                .sessions()
                .fork(SessionsForkRequest {
                    name: None,
                    session_id: SessionId::new(session_id),
                    to_event_id: checkpoint,
                })
                .trace_request("sessions.fork")
                .await
                .context("fork Copilot session")?
                .session_id
                .to_string())
        }
        .await;
        result.map_err(|error| {
            tracing::error!(target: "forge::provider", event_name = "provider.fork.failed",
                provider = "copilot", error = %format_args!("{error:#}"));
            error.downcast::<ProviderError>().unwrap_or_else(|_| {
                native_failure(
                    forge_provider_api::ProviderOperation::ThreadFork,
                    forge_provider_api::ProviderFailureKind::Transport,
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
                self.inner
                    .rpc()
                    .sessions()
                    .read_persisted_events(SessionsReadPersistedEventsRequest {
                        session_id: SessionId::new(session_id),
                        cursor,
                        direction: Some(EventsReadDirection::Forward),
                        max: Some(100),
                    })
                    .trace_request("sessions.readPersistedEvents")
                    .await
                    .map_err(|error| transport_failure(ProviderOperation::ThreadFork, &error))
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
            self.inner
                .rpc()
                .event_log()
                .read(EventLogReadRequest {
                    agent_ids: None,
                    agent_scope: Some(EventsAgentScope::All),
                    cursor,
                    direction: Some(EventsReadDirection::Forward),
                    include_ephemeral: Some(false),
                    max: Some(100),
                    types: Some(serde_json::json!("*")),
                    wait_ms: Some(0),
                })
                .trace_request("session.eventLog.read")
                .await
                .map_err(|error| transport_failure(operation, &error))
        })
        .await
    }

    pub(super) fn client(&self) -> CopilotClient {
        CopilotClient {
            inner: self.inner.client().clone(),
            generation: self.generation.clone(),
        }
    }

    /// Let accepted input proceed while selected MCP servers finish starting.
    ///
    /// Copilot holds a queued turn until its in-flight MCP load settles, which a hung server holds
    /// for the native startup bound. `moveLoadingToBackground` releases only turns already
    /// waiting, so the call follows native acceptance of the input; before any turn waits it is a
    /// no-op. Release is best effort: on failure the turn waits for the load as Copilot defaults to.
    pub async fn release_mcp_loading(&self) {
        if self.mcp_loading.load(std::sync::atomic::Ordering::Acquire) {
            let _ = super::operation::wait(
                self.inner
                    .rpc()
                    .mcp()
                    .move_loading_to_background()
                    .trace_request("session.mcp.moveLoadingToBackground"),
            )
            .await;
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
        self.events.close().await?;
        self.inner.stop_event_loop().await;
        Ok(())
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
            return intake.and_then(|()| self.generation.ensure_healthy());
        }
        let native = self
            .inner
            .disconnect()
            .trace_request("session.detach")
            .await
            .map_err(|error| {
                transport_failure(
                    forge_provider_api::error::ProviderOperation::TurnInterrupt,
                    &error,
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
    /// Interrupt foreground generation while preserving independently owned shell tasks.
    /// Withdraw the identified accepted message if it is safe for the runtime to remove.
    pub(super) async fn withdraw_unanswered(
        &self,
        message: String,
        prompt: String,
    ) -> Result<Withdrawal, ProviderError> {
        #[derive(serde::Deserialize)]
        struct ResultFrame {
            removed: bool,
            interrupted: bool,
        }
        let response = super::request::call(
            self.inner.client(),
            "session.queue.withdrawMessage",
            Some(serde_json::json!({
                "sessionId": self.inner.id(), "messageId": message, "expectedPrompt": prompt,
            })),
        )
        .await;
        match response {
            Ok(response) => {
                let response: ResultFrame = serde_json::from_value(response).map_err(|_| {
                    forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnInterrupt,
                        forge_provider_api::ProviderFailureKind::Protocol,
                    )
                })?;
                Ok(match (response.removed, response.interrupted) {
                    (true, _) => Withdrawal::Removed,
                    (false, true) => Withdrawal::Interrupted,
                    (false, false) => Withdrawal::Refused,
                })
            }
            Err(error) if error.rpc_code() == Some(-32601) => Ok(Withdrawal::Refused),
            Err(error) => Err(transport_failure(
                forge_provider_api::ProviderOperation::TurnInterrupt,
                &error,
            )),
        }
    }

    pub async fn abort(&self) -> Result<(), ProviderError> {
        self.ensure_healthy()?;
        let result = self
            .inner
            .rpc()
            .abort(AbortRequest::default())
            .trace_request("session.abort")
            .await
            .map_err(|error| {
                log_native_failure(forge_provider_api::ProviderOperation::TurnInterrupt, &error);
                ProviderError::Failure(
                    forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnInterrupt,
                        forge_provider_api::ProviderFailureKind::Transport,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Interruption,
                        forge_provider_api::FailureDisposition::Uncertain,
                    ),
                )
            })?;
        if !result.success {
            return Err(ProviderError::Failure(
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderFailureKind::Rejected,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Interruption,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
            ));
        }
        Ok(())
    }

    /// Inspect native tasks before allowing a destructive SDK refresh of the binding.
    pub async fn terminal_snapshot(
        &self,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let tasks = self.native_terminal_tasks().await?;
        let encoded = serde_json::to_value(tasks).map_err(|_| {
            native_failure(
                forge_provider_api::ProviderOperation::TerminalList,
                forge_provider_api::ProviderFailureKind::Protocol,
            )
        })?;
        let inventory = crate::terminal::parse_snapshot(&encoded, true).map_err(|error| {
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
        self.inner
            .rpc()
            .tasks()
            .refresh()
            .trace_request("session.tasks.refresh")
            .await
            .map_err(|error| {
                transport_failure(forge_provider_api::ProviderOperation::TerminalList, &error)
            })?;
        self.inner
            .rpc()
            .tasks()
            .list()
            .trace_request("session.tasks.list")
            .await
            .map_err(|error| {
                transport_failure(forge_provider_api::ProviderOperation::TerminalList, &error)
            })
    }

    /// Stop every detached shell before closing the entire binding.
    pub async fn terminate_all(&self) -> Result<(), ProviderError> {
        let tasks = self.native_terminal_tasks().await?;
        let identities =
            crate::terminal::copilot_task_identities(&tasks.tasks).map_err(|error| {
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
        self.inner
            .set_model(model, Some(model_options(effort, context)?))
            .trace_request("session.model.switchTo")
            .await
            .map(|_| ())
            .map_err(|error| {
                transport_failure(
                    forge_provider_api::error::ProviderOperation::ThreadConfigure,
                    &error,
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
        let result = self
            .inner
            .rpc()
            .model()
            .switch_to(ModelSwitchToRequest {
                model_id: model.to_owned(),
                reasoning_effort: options.reasoning_effort,
                reasoning_summary: options.reasoning_summary,
                context_tier: options.context_tier,
                ..Default::default()
            })
            .trace_request("session.model.switchTo")
            .await
            .map_err(|error| {
                transport_failure(
                    forge_provider_api::ProviderOperation::ThreadConfigure,
                    &error,
                )
            })?;
        confirm_model_switch(model, &result)
    }
    pub async fn skills(&self) -> Result<Vec<SkillDefinition>, ProviderError> {
        let result: Result<Vec<SkillDefinition>> = async {
            let skill_list = self
                .inner
                .rpc()
                .skills()
                .list()
                .trace_request("session.skills.list")
                .await
                .context("list Copilot skills")?;
            Ok(skill_list
                .skills
                .into_iter()
                .filter(|skill| skill.user_invocable)
                .map(|skill| SkillDefinition {
                    scope: None,
                    resource_id: None,
                    name: skill.name,
                    description: skill.description,
                    enabled: skill.enabled,
                    user_invocable: skill.user_invocable,
                    path: skill.path,
                    source: serde_json::to_value(skill.source)
                        .ok()
                        .and_then(|source| source.as_str().map(str::to_owned)),
                    argument_hint: skill.argument_hint,
                })
                .collect())
        }
        .await;
        result.map_err(|error| {
            transport_failure(
                forge_provider_api::error::ProviderOperation::TurnStart,
                error.as_ref(),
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
                match metadata.get_context_attribution()
                    .trace_request("session.metadata.getContextAttribution").await
                {
                    Ok(reply) => {
                        if let Some(report) = reply.context_attribution {
                            return decode_context_attribution(report);
                        }
                    }
                    Err(error) if error.rpc_code() == Some(-32601) => {}
                    Err(error) => return Err(transport_failure(OPERATION, &error)),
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
        let reply = self
            .inner
            .rpc()
            .metadata()
            .context_info(MetadataContextInfoRequest {
                output_token_limit: 0,
                prompt_token_limit: 0,
                provider_id: None,
                selected_model: None,
            })
            .trace_request("session.metadata.contextInfo")
            .await;
        match reply {
            Ok(reply) => reply
                .context_info
                .map(normalize_aggregate_context)
                .transpose(),
            Err(error) if error.rpc_code() == Some(-32601) => Ok(None),
            Err(error) => Err(transport_failure(OPERATION, &error)),
        }
    }

    /// Load tools and optional context attribution for one expanded server.
    pub(super) async fn mcp_details(&self, row: &mut McpDefinition) {
        let rpc = self.inner.rpc();
        let mcp = rpc.mcp();
        let metadata = rpc.metadata();
        let (tools, attribution) = tokio::join!(
            mcp.list_tools(McpListToolsRequest {
                server_name: row.name.clone()
            })
            .trace_request("session.mcp.listTools"),
            metadata
                .get_context_attribution()
                .trace_request("session.metadata.getContextAttribution"),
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
            let identities =
                crate::terminal::copilot_task_identities(&inventory.tasks).map_err(|error| {
                    ProviderError::from(forge_provider_api::ProviderFailure::terminal_inventory(
                        forge_provider_api::ProviderOperation::TerminalTerminate,
                        error,
                    ))
                })?;
            anyhow::ensure!(
                identities.iter().any(|terminal| terminal.as_str() == id),
                "Background terminal is no longer running"
            );
            super::operation::dispatch_for(
                forge_provider_api::ProviderOperation::TerminalTerminate,
            )?;
            let result = self
                .inner
                .rpc()
                .tasks()
                .cancel(github_copilot_sdk::rpc::TasksCancelRequest { id: id.into() })
                .trace_request("session.tasks.cancel")
                .await?;
            anyhow::ensure!(
                result.cancelled,
                "Background terminal could not be cancelled"
            );

            Ok(())
        }
        .await;
        result.map_err(|error| {
            error.downcast::<ProviderError>().unwrap_or_else(|error| {
                transport_failure(
                    forge_provider_api::ProviderOperation::TerminalTerminate,
                    error.as_ref(),
                )
            })
        })
    }
    /// Capture a durable event anchor before sending, independently of process-local cursors.
    pub async fn delivery_boundary(&self) -> Result<(String, Option<String>), ProviderError> {
        let tail = self
            .inner
            .rpc()
            .event_log()
            .tail()
            .trace_request("session.eventLog.tail")
            .await
            .map_err(|error| {
                transport_failure(forge_provider_api::ProviderOperation::TurnStart, &error)
            })?;
        let history = self
            .inner
            .rpc()
            .event_log()
            .read(EventLogReadRequest {
                agent_ids: None,
                direction: Some(EventsReadDirection::Backward),
                include_ephemeral: Some(false),
                cursor: None,
                agent_scope: Some(EventsAgentScope::Primary),
                types: None,
                max: Some(1),
                wait_ms: Some(0),
            })
            .trace_request("session.eventLog.read")
            .await
            .map_err(|error| {
                transport_failure(forge_provider_api::ProviderOperation::TurnStart, &error)
            })?;
        if history.cursor_status != EventsCursorStatus::Ok {
            return Err(native_failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Protocol,
            ));
        }
        Ok((
            tail.cursor,
            history.events.last().map(|event| event.id.clone()),
        ))
    }

    /// Read one pinned durable snapshot without creating, resuming, or activating native history.
    pub async fn find_unclaimed_submission_in(
        client: &github_copilot_sdk::Client,
        session_id: &str,
        anchor: Option<&str>,
        known_receipts: &HashSet<String>,
        content_digest: Option<&str>,
    ) -> std::result::Result<SubmissionReconciliation, ProviderError> {
        let mut cursor = None;
        let mut candidates = Vec::new();
        let mut after_boundary = anchor.is_none();
        loop {
            let history = client
                .rpc()
                .sessions()
                .read_persisted_events(SessionsReadPersistedEventsRequest {
                    session_id: SessionId::new(session_id),
                    cursor,
                    direction: Some(EventsReadDirection::Forward),
                    max: Some(100),
                })
                .trace_request("sessions.readPersistedEvents")
                .await
                .map_err(|error| {
                    transport_failure(
                        forge_provider_api::ProviderOperation::InputReconcile,
                        &error,
                    )
                })?;
            if history.cursor_status != EventsCursorStatus::Ok {
                return Ok(SubmissionReconciliation::Ambiguous);
            }
            for event in history.events {
                if !after_boundary {
                    after_boundary = Some(event.id.as_str()) == anchor;
                    continue;
                }
                if event.agent_id.is_some()
                    || event.event_type != "user.message"
                    || event
                        .data
                        .get("isAutopilotContinuation")
                        .and_then(Value::as_bool)
                        == Some(true)
                    || event
                        .data
                        .get("source")
                        .is_some_and(|source| !source.is_null())
                {
                    continue;
                }
                let Some(message_id) = event.data.get("messageId").and_then(Value::as_str) else {
                    continue;
                };
                candidates.push((
                    message_id.to_owned(),
                    event
                        .data
                        .get("content")
                        .and_then(Value::as_str)
                        .map(str::to_owned),
                ));
            }
            if !history.has_more {
                return Ok(if after_boundary {
                    resolve_unclaimed_submissions(&candidates, known_receipts, content_digest)
                } else {
                    SubmissionReconciliation::Ambiguous
                });
            }
            cursor = Some(history.cursor);
        }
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
                let history = self
                    .inner
                    .rpc()
                    .event_log()
                    .read(EventLogReadRequest {
                        agent_ids: None,
                        direction: None,
                        include_ephemeral: Some(false),
                        cursor: Some(cursor.clone()),
                        agent_scope: Some(EventsAgentScope::Primary),
                        types: None,
                        max: Some(100),
                        wait_ms: Some(0),
                    })
                    .trace_request("session.eventLog.read")
                    .await
                    .context("check exact cancelled input before native truncation")?;
                anyhow::ensure!(
                    history.cursor_status == EventsCursorStatus::Ok,
                    "Copilot retraction boundary expired"
                );
                for event in history.events {
                    last_event = Some(event.id.clone());
                    if event.agent_id.is_some() || event.event_type != "user.message" {
                        continue;
                    }
                    anyhow::ensure!(
                        !found
                            && event.id == event_id
                            && event.data.get("messageId").and_then(Value::as_str)
                                == Some(message_id.as_str()),
                        "Copilot retraction would remove another input"
                    );
                    found = true;
                }
                if !history.has_more {
                    break;
                }
                anyhow::ensure!(
                    history.cursor != cursor && seen.insert(history.cursor.clone()),
                    "Copilot history cursor did not advance"
                );
                cursor = history.cursor;
            }
            anyhow::ensure!(
                found && last_event.as_deref() == Some(boundary.as_str()),
                "Copilot retraction history boundary changed"
            );
            super::operation::dispatch_for(forge_provider_api::ProviderOperation::InputRetract)?;
            let result = self
                .inner
                .rpc()
                .history()
                .truncate(HistoryTruncateRequest { event_id })
                .trace_request("session.history.truncate")
                .await
                .context("rewind output-free Copilot turn")?;
            anyhow::ensure!(
                result.events_removed > 0,
                "Copilot rewind removed no history events"
            );

            Ok(())
        }
        .await;
        result.map_err(|error| {
            error.downcast::<ProviderError>().unwrap_or_else(|error| {
                transport_failure(
                    forge_provider_api::ProviderOperation::InputRetract,
                    error.as_ref(),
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
        let result = self
            .inner
            .rpc()
            .history()
            .truncate(HistoryTruncateRequest { event_id })
            .trace_request("session.history.truncate")
            .await;
        if result.is_err() || self.first_input_after(after).await?.is_some() {
            return Err(forge_provider_api::ProviderFailure::new(
                OPERATION,
                forge_provider_api::ProviderFailureKind::Transport,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Observation,
                forge_provider_api::FailureDisposition::Uncertain,
            )
            .into());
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
            let history = self
                .inner
                .rpc()
                .event_log()
                .read(EventLogReadRequest {
                    agent_ids: None,
                    direction: Some(EventsReadDirection::Forward),
                    include_ephemeral: Some(false),
                    cursor: cursor.clone(),
                    agent_scope: Some(EventsAgentScope::Primary),
                    types: None,
                    max: Some(100),
                    wait_ms: Some(0),
                })
                .trace_request("session.eventLog.read")
                .await
                .map_err(|error| transport_failure(OPERATION, &error))?;
            if history.cursor_status != EventsCursorStatus::Ok {
                return Err(transport());
            }
            for event in history.events {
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
        match self
            .inner
            .rpc()
            .history()
            .compact()
            .trace_request("session.history.compact")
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
            Err(error) if error.rpc_code().is_some() => {
                log_native_failure(OPERATION, &error);
                Ok(compaction(
                    CompactionState::Failed,
                    forge_provider_api::compaction::CompactionResult {
                        error: Some(forge_provider_api::ProviderFailure::new(
                            OPERATION,
                            forge_provider_api::ProviderFailureKind::Rejected,
                        )),
                        provider_explanation: error.message().and_then(declined_compaction_reason),
                        ..Default::default()
                    },
                ))
            }
            Err(error) => Err(transport_failure(OPERATION, &error)),
        }
    }
    pub async fn steer(
        &self,
        input: MessageInput,
        receipt: Option<Arc<dyn InputReceipt>>,
        scope: &forge_provider_api::InvocationScope,
        workspace: &str,
        authority: super::turn::NativeSendAuthority<'_>,
        trace: &super::input::DeliveryTrace,
    ) -> Result<String, ProviderError> {
        self.ensure_healthy()?;
        let message = super::input::message(input.prompt, input.attachments.iter())
            .with_mode(DeliveryMode::Immediate);
        if let Some(receipt) = &receipt {
            let (cursor, anchor) = self.delivery_boundary().await?;
            self.ensure_healthy()?;
            receipt
                .clone()
                .record_sending(Some(super::prompt::sending_recovery_token(
                    scope.thread_id.clone(),
                    receipt.id().clone(),
                    receipt.attempt_id()?,
                    super::prompt::NativeDeliveryBoundary {
                        session_id: self.id(),
                        cursor,
                        anchor,
                    },
                    workspace.to_owned(),
                    hex::encode(Sha256::digest(message.prompt.as_bytes())),
                )?))
                .await
                .inspect_err(|error| {
                    trace.failure(
                        super::input::DeliveryStage::SendingReceipt,
                        super::error::trace_failure_kind(error),
                        None,
                    )
                })?;
        }
        self.ensure_healthy()?;
        let accepted = match super::input::send(&self.inner, message, None, authority, trace).await
        {
            Ok(accepted) => accepted,
            Err(error) => {
                if super::operation::current().is_some_and(|operation| !operation.dispatched())
                    && let Some(receipt) = &receipt
                {
                    receipt.clone().record_rejected(error.clone()).await?;
                }
                return Err(error);
            }
        };
        if let Some(receipt) = receipt {
            let receipt_id = receipt.id().clone();
            let attempt_id = receipt.attempt_id()?;
            receipt
                .record_accepted(Some(super::prompt::accepted_recovery_token(
                    receipt_id,
                    attempt_id,
                    scope.thread_id.clone(),
                    self.id(),
                    accepted.clone(),
                )?))
                .await
                .map_err(|error| {
                    trace.failure(
                        super::input::DeliveryStage::AcceptanceReceipt,
                        super::error::trace_failure_kind(&error),
                        None,
                    );
                    ProviderError::DeliveryUncertain
                })?;
        }
        Ok(accepted)
    }
    pub async fn reconcile_skills(&self, selected: &[SkillSelection]) -> Result<(), ProviderError> {
        let result: Result<()> = async {
            let mut stage = "inspect Copilot skill selection";
            super::operation::wait(async {
                let loaded = self
                    .inner
                    .rpc()
                    .skills()
                    .list()
                    .trace_request("session.skills.list")
                    .await
                    .context("inspect Copilot skill selection")?;
                for skill in loaded.skills.iter().filter(|skill| {
                    skill.enabled
                        && !selected
                            .iter()
                            .any(|wanted| wanted.name == skill.name && wanted.enabled)
                }) {
                    self.inner
                        .rpc()
                        .skills()
                        .disable(SkillsDisableRequest {
                            name: skill.name.clone(),
                        })
                        .trace_request("session.skills.disable")
                        .await
                        .with_context(|| {
                            format!("exclude unselected Copilot skill {}", skill.name)
                        })?;
                }
                stage = "verify Copilot skill selection";
                let loaded = self
                    .inner
                    .rpc()
                    .skills()
                    .list()
                    .trace_request("session.skills.list")
                    .await
                    .context("verify Copilot skill selection")?;
                for skill in selected {
                    let enabled = loaded
                        .skills
                        .iter()
                        .any(|candidate| candidate.name == skill.name && candidate.enabled);
                    anyhow::ensure!(
                        enabled == skill.enabled,
                        "Copilot did not apply skill selection for {}",
                        skill.name
                    );
                }
                Ok::<_, anyhow::Error>(())
            })
            .await
            .with_context(|| {
                format!("Copilot resource verification timed out while attempting to {stage}")
            })
            .and_then(|result| result)
        }
        .await;
        result.map_err(|error| {
            transport_failure(
                forge_provider_api::error::ProviderOperation::TurnStart,
                error.as_ref(),
            )
        })
    }
}

/// Admit only an authoritative applied acknowledgement for the requested model.
fn confirm_model_switch(model: &str, result: &ModelSwitchToResult) -> Result<(), ProviderError> {
    if result.persistence_error.is_some() {
        return Err(native_failure(
            forge_provider_api::ProviderOperation::ThreadConfigure,
            forge_provider_api::ProviderFailureKind::Runtime,
        ));
    }
    if result.status.as_deref() != Some("applied")
        || result.deferred == Some(true)
        || result.model_id.as_deref() != Some(model)
    {
        return Err(native_failure(
            forge_provider_api::ProviderOperation::ThreadConfigure,
            forge_provider_api::ProviderFailureKind::Protocol,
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

/// Compare a native history message with the private digest in a Sending checkpoint.
pub(super) fn content_matches(expected: Option<&str>, content: &str) -> bool {
    expected.is_none_or(|expected| hex::encode(Sha256::digest(content.as_bytes())) == expected)
}

/// Select exactly one unclaimed history input matching the persisted content evidence.
pub(super) fn resolve_unclaimed_submissions(
    candidates: &[(String, Option<String>)],
    known_receipts: &HashSet<String>,
    content_digest: Option<&str>,
) -> SubmissionReconciliation {
    let unclaimed = candidates
        .iter()
        .filter(|(message_id, _)| !known_receipts.contains(message_id))
        .collect::<Vec<_>>();
    let matching = unclaimed
        .iter()
        .filter(|(_, content)| {
            content_digest.is_none_or(|expected| {
                content
                    .as_deref()
                    .is_some_and(|content| content_matches(Some(expected), content))
            })
        })
        .map(|(message_id, _)| message_id.as_str())
        .collect::<Vec<_>>();
    match matching.as_slice() {
        [message_id] => SubmissionReconciliation::Found((*message_id).to_owned()),
        [] if unclaimed.is_empty() => SubmissionReconciliation::NotFound,
        [] => SubmissionReconciliation::ContentMismatch,
        _ => SubmissionReconciliation::Ambiguous,
    }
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

/// Keep the CLI's explanation of a declined compaction without its JSON-RPC request wrapper.
///
/// The CLI reports a handler error as "Request <method> failed with message: <reason>"; only
/// the reason is the CLI's answer to the user.
fn declined_compaction_reason(message: &str) -> Option<forge_provider_api::SanitizedMessage> {
    let reason = message
        .split_once(" failed with message: ")
        .map_or(message, |(_, reason)| reason);
    forge_provider_api::SanitizedMessage::new(reason.trim()).ok()
}

fn mcp_query_failure(error: anyhow::Error) -> ProviderError {
    let cause = transport_failure(
        forge_provider_api::ProviderOperation::McpList,
        error.as_ref(),
    );
    match error
        .downcast_ref::<github_copilot_sdk::Error>()
        .and_then(super::mcp::rpc_error_detail)
    {
        Some(explanation) => ProviderError::Explained {
            cause: Box::new(cause),
            explanation,
        },
        None => cause,
    }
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

fn transport_failure(
    operation: forge_provider_api::ProviderOperation,
    error: &(dyn std::error::Error + 'static),
) -> ProviderError {
    log_native_failure(operation, error);
    native_failure(
        operation,
        forge_provider_api::ProviderFailureKind::Transport,
    )
}

/// Record native display causes without serializing SDK response payloads.
pub(super) fn log_native_failure(
    operation: forge_provider_api::ProviderOperation,
    error: &(dyn std::error::Error + 'static),
) {
    tracing::error!(target: "forge::provider", event_name = "provider.failure",
        provider = "copilot", operation = ?operation, error = %super::super::error::Diagnostic(error));
}

fn native_failure(
    operation: forge_provider_api::error::ProviderOperation,
    kind: forge_provider_api::error::ProviderFailureKind,
) -> ProviderError {
    ProviderError::Failure(forge_provider_api::ProviderFailure::new(operation, kind))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Mutex;
    use tracing::{
        field::{Field, Visit},
        instrument::WithSubscriber,
    };
    use tracing_subscriber::{Layer, layer::SubscriberExt};

    struct CapturedError(Arc<Mutex<Vec<String>>>);

    impl Visit for CapturedError {
        /// Capture only the emitted cause, never unrelated SDK fields.
        fn record_debug(&mut self, field: &Field, value: &dyn std::fmt::Debug) {
            if field.name() == "error" {
                self.0.lock().unwrap().push(format!("{value:?}"));
            }
        }
    }

    impl<SubscriberType: tracing::Subscriber> Layer<SubscriberType> for CapturedError {
        /// Observe the real adapter's diagnostic emission before normalization.
        fn on_event(
            &self,
            event: &tracing::Event<'_>,
            _context: tracing_subscriber::layer::Context<'_, SubscriberType>,
        ) {
            event.record(&mut CapturedError(self.0.clone()));
        }
    }

    /// Publish each tier's context limit without adding the model's output budget.
    #[tokio::test]
    async fn model_list_publishes_context_tier_sizes() {
        let (client, peer) = super::super::test_peer::client(|request| {
            assert_eq!(request["method"], "models.list");
            let catalog = serde_json::json!({"models": [{
                "id": "tiered",
                "name": "Tiered",
                "capabilities": {"limits": {
                    "max_context_window_tokens": 1100000,
                    "max_output_tokens": 128000
                }},
                "billing": {"tokenPrices": {
                    "maxPromptTokens": 272000,
                    "longContext": {"maxPromptTokens": 1068000}
                }}
            }]});
            vec![super::super::test_peer::response(request, catalog)]
        });
        let client = CopilotClient::new(client, None);
        let models = client.models().await.unwrap();
        let [model] = models.as_slice() else {
            panic!("expected one model, got {}", models.len());
        };
        assert_eq!(model.default_context_window.as_deref(), Some("default"));
        let windows: Vec<_> = model
            .context_window
            .iter()
            .map(|window| (window.id.as_str(), window.token_limit))
            .collect();
        let default = ("default", Some(272_000));
        let long = ("long_context", Some(1_068_000));
        assert_eq!(windows, [default, long]);
        client.stop().await.unwrap();
        peer.collected().await;
    }

    /// Keep a single model-wide size, and leave incomplete tier budgets unknown.
    #[tokio::test]
    async fn model_list_distinguishes_single_tier_and_incomplete_tier_limits() {
        let (client, peer) = super::super::test_peer::client(|request| {
            assert_eq!(request["method"], "models.list");
            let catalog = serde_json::json!({"models": [{
                "id": "single",
                "name": "Single",
                "capabilities": {"limits": {"max_context_window_tokens": 272000}}
            }, {
                "id": "partially-sized",
                "name": "Partially Sized",
                "capabilities": {"limits": {
                    "max_context_window_tokens": 1100000,
                    "max_output_tokens": 32000
                }},
                "billing": {"tokenPrices": {
                    "contextMax": 168000,
                    "longContext": {"inputPrice": 1.0}
                }}
            }, {
                "id": "missing-output",
                "name": "Missing Output",
                "capabilities": {"limits": {"max_context_window_tokens": 1100000}},
                "billing": {"tokenPrices": {
                    "maxPromptTokens": 168000,
                    "longContext": {"maxPromptTokens": 1068000}
                }}
            }]});
            vec![super::super::test_peer::response(request, catalog)]
        });
        let client = CopilotClient::new(client, None);
        let models = client.models().await.unwrap();
        let windows = |id| {
            models
                .iter()
                .find(|model| model.id == id)
                .unwrap()
                .context_window
                .iter()
                .map(|window| (window.id.as_str(), window.token_limit))
                .collect::<Vec<_>>()
        };
        assert_eq!(windows("single"), [("default", Some(272_000))]);
        let partial = [("default", Some(168_000)), ("long_context", None)];
        assert_eq!(windows("partially-sized"), partial);
        assert_eq!(
            windows("missing-output"),
            [
                ("default", Some(168_000)),
                ("long_context", Some(1_068_000))
            ]
        );
        client.stop().await.unwrap();
        peer.collected().await;
    }

    /// Keep native catalog causes in diagnostics without changing normalized errors or logging RPC data.
    #[tokio::test]
    async fn model_list_failure_logs_native_cause_before_normalization() {
        let captured = Arc::new(Mutex::new(Vec::new()));
        let subscriber =
            tracing_subscriber::Registry::default().with(CapturedError(captured.clone()));
        let (client, peer) = super::super::test_peer::client(|request| {
            assert_eq!(request["method"], "models.list");
            vec![
                serde_json::json!({"jsonrpc":"2.0","id":request["id"],"error":{
                    "code":-32603,"message":"native-catalog-cause","data":{"token":"private-rpc-data"}
                }}),
            ]
        });
        let client = CopilotClient::new(client, None);
        let error = client
            .models()
            .with_subscriber(subscriber)
            .await
            .unwrap_err();
        assert!(!error.to_string().contains("native-catalog-cause"));
        let recorded = captured.lock().unwrap().join("\n");
        assert!(
            recorded.contains("list Copilot models") && recorded.contains("native-catalog-cause"),
            "{recorded}"
        );
        assert!(!recorded.contains("private-rpc-data"));
        client.stop().await.unwrap();
        peer.collected().await;
    }

    /// Keep persisted-history failures actionable without exposing native RPC data to callers.
    #[tokio::test]
    async fn reconciliation_failure_logs_native_cause_before_normalization() {
        let captured = Arc::new(Mutex::new(Vec::new()));
        let subscriber =
            tracing_subscriber::Registry::default().with(CapturedError(captured.clone()));
        let (client, peer) = super::super::test_peer::client(|request| {
            vec![
                serde_json::json!({"jsonrpc":"2.0","id":request["id"],"error":{
                    "code":-32603,"message":"native-history-cause","data":{"token":"private-rpc-data"}
                }}),
            ]
        });
        let error = CopilotSession::find_unclaimed_submission_in(
            &client,
            "native-session",
            None,
            &HashSet::new(),
            None,
        )
        .with_subscriber(subscriber)
        .await
        .unwrap_err();
        assert!(!error.to_string().contains("native-history-cause"));
        let recorded = captured.lock().unwrap().join("\n");
        assert!(recorded.contains("native-history-cause"), "{recorded}");
        assert!(!recorded.contains("private-rpc-data"));
        client.stop().await.unwrap();
        peer.collected().await;
    }
}
