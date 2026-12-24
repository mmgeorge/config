//! Bind Forge thread operations to a live Copilot SDK session.

use crate::catalog::skill_definition;
use crate::client::CopilotClient;
use crate::error::{native_failure, transport_failure};
use crate::failure::{Context, Result};
use crate::fork_cut::{ForkCut, resolve_fork_cut};
use copilot_sdk::rpc::*;
use copilot_sdk::session_events::ReasoningSummary;
use copilot_sdk::types::ContextTier;
use copilot_sdk::SetModelOptions;
use forge_provider_api::catalog::{McpDefinition, McpToolDefinition, SkillDefinition};
use forge_provider_api::{
    CheckpointId, Compaction, CompactionState, FailureDisposition, ProviderError,
    ProviderErrorKind, ProviderOperation, ProviderPhase,
};
use std::collections::{BTreeSet, HashSet};

use std::path::Path;
use std::sync::Arc;

/// Retain the SDK session, its event subscription, and state owned by the binding.
pub struct CopilotThread {
    pub(crate) agent_settings: tokio::sync::Mutex<crate::agent_settings::AgentSettings>,
    pub(crate) sdk_session: Arc<copilot_sdk::session::Session>,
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

impl CopilotThread {
    /// Find the fork cut in the exact live binding's durable event order.
    pub(super) async fn fork_cut(
        &self,
        checkpoint: &CheckpointId,
        operation: ProviderOperation,
    ) -> Result<Option<ForkCut>, ProviderError> {
        resolve_fork_cut(checkpoint, operation, |cursor| async move {
            crate::transport::request::typed(
                "session.eventLog.read",
                self.sdk_session.rpc().event_log().read(EventLogReadRequest {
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
            inner: self.sdk_session.client().clone(),
            generation: self.generation.clone(),
        }
    }

    /// Reject reuse of a cached binding whose shared client has failed.
    pub fn ensure_healthy(&self) -> Result<(), ProviderError> {
        self.generation.ensure_healthy()
    }

    /// Get the SDK session ID, which also identifies persisted Copilot history.
    pub fn native_session_id(&self) -> String {
        self.sdk_session.id().to_string()
    }
    pub fn workspace_path(&self) -> Option<&Path> {
        self.sdk_session.workspace_path()
    }
    pub fn cwd(&self) -> &Path {
        self.sdk_session.cwd()
    }
    pub async fn disconnect(&self) -> Result<(), ProviderError> {
        let intake = self.events.close().await;
        if self.generation.is_collected() {
            self.sdk_session.stop_event_loop().await;
            return intake;
        }
        if self.events.client_stopped() {
            // A stopped transport is not proof that its process and resources were collected.
            // Keep cleanup ownership until the registry collects the runtime.
            return match (intake, self.generation.ensure_healthy()) {
                (Err(primary), Err(cleanup)) => Err(forge_provider_runtime::error::with_cleanup(
                    primary,
                    vec![cleanup],
                )),
                (Ok(()), result) | (result, Ok(())) => result,
            };
        }
        let native = crate::transport::request::typed("session.detach", self.sdk_session.disconnect())
            .await
            .map_err(|error| {
                transport_failure(
                    forge_provider_api::error::ProviderOperation::TurnInterrupt,
                    error,
                )
            });
        match (intake, native) {
            (Err(cause), Err(cleanup)) => Err(ProviderError::OperationAndCleanupFailed {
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
            self.sdk_session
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
                    ProviderErrorKind::Protocol,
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
            self.sdk_session.rpc().abort(AbortRequest::default()),
        )
        .await
        .map_err(|error| {
            ProviderError::from_failure(
                forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderErrorKind::Transport,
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
                forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderErrorKind::Rejected,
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
            self.sdk_session.rpc().plan().read_sql_todos_with_dependencies(),
        ))
        .await?
        .map_err(|error| transport_failure(operation, error))?;
        crate::events::decode::todos(snapshot.rows)
            .ok_or_else(|| native_failure(operation, ProviderErrorKind::Protocol))
    }

    /// Inspect native tasks before allowing a destructive SDK refresh of the binding.
    pub async fn terminal_snapshot(
        &self,
    ) -> Result<forge_provider_api::terminal::TerminalInventory, ProviderError> {
        let tasks = self.native_terminal_tasks().await?;
        let inventory =
            crate::task::parse_snapshot(tasks.tasks.iter().map(crate::transport::wire::fields))
                .map_err(|error| {
                    forge_provider_api::ProviderOperationError::terminal_inventory(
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
            self.sdk_session.rpc().tasks().refresh(),
        )
        .await
        .map_err(|error| {
            transport_failure(forge_provider_api::ProviderOperation::TerminalList, error)
        })?;
        crate::transport::request::typed("session.tasks.list", self.sdk_session.rpc().tasks().list())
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
            forge_provider_api::ProviderOperationError::terminal_inventory(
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
            self.sdk_session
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
            self.sdk_session.rpc().model().switch_to(ModelSwitchToRequest {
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
                self.sdk_session.rpc().skills().list(),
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
    /// Load tools and optional context attribution for one expanded server.
    pub(super) async fn mcp_details(&self, row: &mut McpDefinition) {
        let rpc = self.sdk_session.rpc();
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
                ProviderError::from(forge_provider_api::ProviderOperationError::terminal_inventory(
                    forge_provider_api::ProviderOperation::TerminalTerminate,
                    error,
                ))
            })?;
            crate::failure::ensure!(
                identities.iter().any(|terminal| terminal.as_str() == id),
                "Background terminal is no longer running"
            );
            super::operation::start_mutation_for(
                forge_provider_api::ProviderOperation::TerminalTerminate,
            )?;
            let result = crate::transport::request::typed(
                "session.tasks.cancel",
                self.sdk_session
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
    pub async fn history_boundary(&self) -> Result<(String, Option<String>), ProviderError> {
        let tail = crate::transport::request::typed(
            "session.eventLog.tail",
            self.sdk_session.rpc().event_log().tail(),
        )
        .await
        .map_err(|error| {
            transport_failure(forge_provider_api::ProviderOperation::TurnStart, error)
        })?;
        let history = crate::transport::request::typed(
            "session.eventLog.read",
            self.sdk_session.rpc().event_log().read(EventLogReadRequest {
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
                forge_provider_api::ProviderErrorKind::Protocol,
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
                    self.sdk_session.rpc().event_log().read(EventLogReadRequest {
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
            super::operation::start_mutation_for(forge_provider_api::ProviderOperation::InputRetract)?;
            let result = crate::transport::request::typed(
                "session.history.truncate",
                self.sdk_session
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
        super::operation::start_mutation_for(OPERATION)?;
        let result = crate::transport::request::typed(
            "session.history.truncate",
            self.sdk_session
                .rpc()
                .history()
                .truncate(HistoryTruncateRequest { event_id }),
        )
        .await;
        if result.is_err() || self.first_input_after(after).await?.is_some() {
            return Err(ProviderError::from_failure(
                forge_provider_api::ProviderOperationError::new(OPERATION, ProviderErrorKind::Transport)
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
                forge_provider_api::ProviderErrorKind::Transport,
            )
        };
        let mut cursor = None;
        let mut past_checkpoint = after.is_none();
        let mut seen = HashSet::new();
        loop {
            let history = crate::transport::request::typed(
                "session.eventLog.read",
                self.sdk_session.rpc().event_log().read(EventLogReadRequest {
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
                forge_provider_api::ProviderErrorKind::Rejected,
            ))
        }
    }

    /// Compact native history and report the outcome under the Harness thread that owns it.
    ///
    /// `thread_id` is the owner's Harness thread, not the native session identity, because the
    /// host settles the attempt only for the thread it addressed. A JSON-RPC error answer
    /// is the CLI declining or failing the request, such as "Nothing to compact.", so it returns
    /// as a failed compaction carrying the CLI's own words rather than as a transport failure.
    pub async fn compact(
        &self,
        id: String,
        thread_id: &forge_provider_api::ThreadId,
    ) -> Result<Compaction, ProviderError> {
        const OPERATION: forge_provider_api::ProviderOperation =
            forge_provider_api::ProviderOperation::ThreadCompact;
        super::operation::start_mutation_for(OPERATION)?;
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
            self.sdk_session.rpc().history().compact(),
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
                    error: Some(forge_provider_api::ProviderOperationError::new(
                        OPERATION,
                        forge_provider_api::ProviderErrorKind::Rejected,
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
            let rpc = self.sdk_session.rpc();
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
                        skills.enable(SkillsEnableRequest {
                            name: skill.name.clone(),
                        }),
                    )
                    .await
                    .context("enable Copilot skill")?;
                } else {
                    crate::transport::request::typed(
                        "session.skills.disable",
                        skills.disable(SkillsDisableRequest {
                            name: skill.name.clone(),
                        }),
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
                let reported_enabled = verified
                    .skills
                    .iter()
                    .any(|skill| skill.name == *name && skill.enabled);
                crate::failure::ensure!(
                    reported_enabled == *enabled,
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
            forge_provider_api::ProviderOperationError::new(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Runtime,
            ),
            Some(message.clone()),
        ));
    }
    if result.status.as_deref() != Some("applied")
        || result.deferred == Some(true)
        || result.model_id.as_deref() != Some(model)
    {
        return Err(ProviderError::from_failure(
            forge_provider_api::ProviderOperationError::new(
                ProviderOperation::ThreadConfigure,
                ProviderErrorKind::Protocol,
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
            return Err(forge_provider_api::capability::UnsupportedCapabilityError(
                forge_provider_api::capability::ProviderFeature::ContextWindowSelection,
            )
            .into());
        }
    };
    options = options.with_context_tier(context_tier);
    Ok(options)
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
                message_tokens: context.conversation_tokens.and_then(count),
                system_tokens: context.system_tokens.and_then(count),
                tool_definitions_tokens: context.tool_definitions_tokens.and_then(count),
            }
        }),
        error: (!native.success).then(|| {
            forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::ThreadCompact,
                forge_provider_api::ProviderErrorKind::Unknown,
            )
        }),
        ..Default::default()
    }
}

/// Extract native messages through the context attached to a typed SDK error.
fn contextual_transport_failure(
    operation: ProviderOperation,
    error: crate::CopilotError,
) -> ProviderError {
    super::error::contextual_failure(operation, ProviderErrorKind::Transport, error)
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
            ProviderErrorKind::Protocol
        );
        reply.persistence_error = Some("Settings could not be saved".into());
        let error = confirm_model_switch("model", &reply).unwrap_err();
        assert_eq!(error.message(), Some("Settings could not be saved"));
        assert_eq!(
            error.primary_failure().unwrap().kind(),
            ProviderErrorKind::Runtime
        );
    }
}
