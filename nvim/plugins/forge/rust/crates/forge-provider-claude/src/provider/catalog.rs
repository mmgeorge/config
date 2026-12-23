//! Discover models, agents, skills and MCP servers.

use super::ClaudeProvider;
use crate::process::SessionStart;
use crate::transport::wire::control::{AgentInfo, InitializeResponse, OutboundControl};
use forge_provider_api::catalog::{
    AgentDefinition, McpDefinition, McpStatus, McpTransportKind, QueryContext, SkillDefinition,
};
use forge_provider_api::retained_operation::{Interruption, Store, without_cleanup};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::resource_cleanup::ResourceCleanup;
use std::collections::{BTreeMap, BTreeSet};

/// Identify unambiguous Agent tool selectors without reconstructing a native definition.
/// Forks always inherit the parent settings, and anonymous metadata cannot identify a role.
pub(super) fn invocation_roles(agents: &[AgentInfo]) -> BTreeSet<&str> {
    let mut seen = BTreeSet::new();
    let mut eligible = BTreeSet::new();
    for agent in agents {
        let name = agent.name.as_str();
        if !seen.insert(name) {
            eligible.remove(name);
        } else if !name.is_empty()
            && name.trim() == name
            && name != "fork"
            && agent
                .description
                .as_deref()
                .is_some_and(|text| !text.trim().is_empty())
        {
            eligible.insert(name);
        }
    }
    eligible
}

impl ClaudeProvider {
    pub(super) async fn query_models(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        self.observe_catalog(
            &self.operations.models,
            ProviderOperation::ModelList,
            context,
            query,
            |provider, context, query, cleanup| async move {
                provider.list_models(context, query, cleanup).await
            },
        )
        .await
    }

    pub(super) async fn query_agents(
        &self,
        context: OperationContext,
        query: QueryContext,
    ) -> Result<Option<Vec<AgentDefinition>>, ProviderError> {
        self.observe_catalog(
            &self.operations.agents,
            ProviderOperation::Inspect,
            context,
            query,
            |provider, context, query, cleanup| async move {
                let mut observed = BTreeMap::new();
                let agents = match query {
                    QueryContext::Binding(binding) => {
                        let session = provider.binding(&binding, ProviderOperation::Inspect)?;
                        session.state.ensure_admission(ProviderOperation::Inspect)?;
                        observed = session.state.observed_agent_settings().await;
                        session.conversation.agents().await
                    }
                    QueryContext::Workspace(workspace) => {
                        provider
                            .workspace_catalog(
                                &context,
                                &workspace.workspace,
                                cleanup,
                                SessionStart::AgentCatalog,
                            )
                            .await?
                            .agents
                    }
                };
                Ok(agents.map(|agents| {
                    let roles = invocation_roles(&agents);
                    agents
                        .iter()
                        .map(|agent| {
                            let eligible = roles.contains(agent.name.as_str());
                            AgentDefinition {
                                name: agent.name.clone(),
                                description: agent.description.clone(),
                                model: agent.model.clone(),
                                effort: agent.effort.clone(),
                                applied: observed.remove(&agent.name).filter(|_| eligible),
                                controls: forge_provider_api::catalog::AgentControls {
                                    model_ids: eligible.then_some(crate::AGENT_MODELS),
                                    enablement: eligible,
                                    model: eligible,
                                    effort: eligible,
                                },
                                ..Default::default()
                            }
                        })
                        .collect()
                }))
            },
        )
        .await
    }

    async fn observe_catalog<Output, Work>(
        &self,
        store: &Store<QueryContext, Output>,
        operation: ProviderOperation,
        context: OperationContext,
        query: QueryContext,
        fetch: impl FnOnce(Self, OperationContext, QueryContext, ResourceCleanup) -> Work,
    ) -> Result<Output, ProviderError>
    where
        Output: Clone + Send + 'static,
        Work: Future<Output = Result<Output, ProviderError>> + Send + 'static,
    {
        // Workspace discovery owns a disposable native process; interruption must collect it.
        let cleanup = self.cleanup.scope();
        let interrupt_cleanup = cleanup.clone();
        let work = fetch(self.clone(), context.clone(), query.clone(), cleanup);
        store
            .observe(context, operation, query, work, move |interruption| {
                interrupt_cleanup.close_admission();
                Interruption::new(
                    interruption.failure(
                        operation,
                        ProviderPhase::Observation,
                        FailureDisposition::Unchanged,
                    ),
                    async move { interrupt_cleanup.shutdown().await },
                )
            })
            .await
    }

    pub(super) async fn query_skills(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let provider = self.clone();
        let payload = query.clone();
        self.operations
            .skills
            .observe(
                context,
                ProviderOperation::SkillList,
                payload,
                async move { provider.list_skills(query).await },
                without_cleanup(
                    ProviderOperation::SkillList,
                    ProviderPhase::Observation,
                    FailureDisposition::Unchanged,
                ),
            )
            .await
    }

    pub(super) async fn query_mcp(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        let provider = self.clone();
        let payload = query.clone();
        self.operations
            .mcp
            .observe(
                context,
                ProviderOperation::McpList,
                payload,
                async move { provider.list_mcp(query).await },
                without_cleanup(
                    ProviderOperation::McpList,
                    ProviderPhase::Observation,
                    FailureDisposition::Unchanged,
                ),
            )
            .await
    }

    async fn list_models(
        &self,
        context: OperationContext,
        request: forge_provider_api::catalog::QueryContext,
        cleanup: ResourceCleanup,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        match request {
            forge_provider_api::catalog::QueryContext::Binding(binding) => {
                let session = self.binding(&binding, ProviderOperation::ModelList)?;
                session
                    .state
                    .ensure_admission(ProviderOperation::ModelList)?;
                Ok(session.conversation.models().await)
            }
            forge_provider_api::catalog::QueryContext::Workspace(workspace) => {
                self.model_catalog
                    .get_or_load(async {
                        let initialized = self
                            .workspace_catalog(
                                &context,
                                &workspace.workspace,
                                cleanup,
                                SessionStart::Ephemeral,
                            )
                            .await?;
                        Ok(crate::transport::conversation::provider_models(
                            &initialized,
                            "default",
                        ))
                    })
                    .await
            }
        }
    }

    async fn workspace_catalog(
        &self,
        context: &OperationContext,
        workspace: &str,
        cleanup: ResourceCleanup,
        start: SessionStart,
    ) -> Result<InitializeResponse, ProviderError> {
        self.validate_runtime(context).await?;
        let result = crate::transport::conversation::workspace_catalog(
            &*self.launcher,
            workspace,
            &cleanup,
            start,
        )
        .await;
        match (result, cleanup.shutdown().await) {
            (Ok(catalog), Ok(())) => Ok(catalog),
            (Err(cause), Ok(())) => Err(cause),
            (Ok(_), Err(cleanup)) => Err(cleanup),
            (Err(cause), Err(cleanup)) => Err(ProviderError::OperationAndCleanupFailed {
                cause: Box::new(cause),
                cleanup: Box::new(cleanup),
            }),
        }
    }

    async fn list_skills(
        &self,
        request: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::catalog::SkillDefinition>, ProviderError> {
        let binding = match request {
            forge_provider_api::catalog::QueryContext::Binding(binding) => binding,
            forge_provider_api::catalog::QueryContext::Workspace(_) => {
                return Err(forge_provider_api::capability::UnsupportedCapability(
                    forge_provider_api::capability::ProviderFeature::SkillCatalog,
                )
                .into());
            }
        };
        let session = self.binding(&binding, ProviderOperation::SkillList)?;
        session
            .state
            .ensure_admission(ProviderOperation::SkillList)?;
        let loaded = session.conversation.skills().await.ok_or_else(|| {
            forge_provider_api::capability::UnsupportedCapability(
                forge_provider_api::capability::ProviderFeature::SkillCatalog,
            )
        })?;
        Ok(loaded
            .into_iter()
            .map(|name| SkillDefinition {
                resource_id: None,
                scope: None,
                path: None,
                name,
                description: String::new(),
                user_invocable: true,
                source: None,
                argument_hint: None,
                enabled: true,
            })
            .collect())
    }

    async fn list_mcp(
        &self,
        query: forge_provider_api::catalog::McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        use crate::transport::wire::control::{McpConnectionStatus, McpStatusResponse};
        use forge_provider_api::catalog::McpQuery;
        let binding = match query.context() {
            forge_provider_api::catalog::QueryContext::Binding(binding) => binding,
            forge_provider_api::catalog::QueryContext::Workspace(_) => {
                return Err(forge_provider_api::capability::UnsupportedCapability(
                    forge_provider_api::capability::ProviderFeature::McpCatalog,
                )
                .into());
            }
        };
        let session = self.binding(binding, ProviderOperation::McpList)?;
        session.state.ensure_admission(ProviderOperation::McpList)?;
        let details = match query {
            McpQuery::Configured(_) | McpQuery::Observed(_) => None,
            McpQuery::Details { name, .. } => Some(name),
        };
        let reply = session
            .conversation
            .request(ProviderOperation::McpList, OutboundControl::McpStatus {})
            .await?;
        let reply: McpStatusResponse = reply.map_err(|error| {
            failure(ProviderOperation::McpList, ProviderFailureKind::Protocol).with_source(error)
        })?;
        let mut definitions = BTreeMap::new();
        for row in reply.mcp_servers {
            if row.name == crate::tools::targets::HOST_TOOL_SERVER {
                continue;
            }
            let definition = definitions
                .entry(row.name.clone())
                .or_insert_with(|| mcp_definition(&row.name));
            if let Some(config) = row.config {
                definition.transport = match config.kind.as_deref() {
                    Some("stdio") => McpTransportKind::Stdio,
                    Some("http") => McpTransportKind::Http,
                    Some("sse") => McpTransportKind::Sse,
                    _ => definition.transport,
                };
            }
            definition.status = match row.status {
                McpConnectionStatus::Connected => McpStatus::Connected,
                McpConnectionStatus::Failed => McpStatus::Failed,
                McpConnectionStatus::NeedsAuth => McpStatus::NeedsAuthentication,
                McpConnectionStatus::Pending => McpStatus::Loading,
                McpConnectionStatus::Disabled => McpStatus::Disabled,
                McpConnectionStatus::Unknown => McpStatus::Unavailable,
            };
            definition.enabled = definition.status != McpStatus::Disabled;
            definition.status_detail = row
                .error
                .as_ref()
                .and_then(forge_provider_runtime::error::McpError::detail);
            if details.as_ref() == Some(&row.name) {
                match row.tools {
                    Some(tools) => definition.tools = tools,
                    None => {
                        definition.tool_error = forge_provider_api::SanitizedMessage::mcp_detail(
                            "Claude did not report a tool list",
                        )
                    }
                }
            }
        }
        if let Some(name) = details {
            return Ok(definitions.remove(&name).into_iter().collect());
        }
        Ok(definitions.into_values().collect())
    }
}

fn mcp_definition(name: &str) -> McpDefinition {
    McpDefinition {
        resource_id: None,
        scope: None,
        source_path: None,
        name: name.to_owned(),
        transport: McpTransportKind::Unknown,
        enabled: true,
        status: McpStatus::Unavailable,
        status_detail: None,
        token_count: None,
        token_estimated: false,
        tools: Vec::new(),
        tool_error: None,
    }
}
