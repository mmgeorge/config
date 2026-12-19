//! Discover models, skills and MCP servers.

use super::ClaudeProvider;
use crate::transport::wire::control::OutboundControl;
use forge_provider_api::catalog::{McpDefinition, McpStatus, McpTransportKind, SkillDefinition};
use forge_provider_api::retained_operation::{Interruption, without_cleanup};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::resource_cleanup::ResourceCleanup;
use std::collections::BTreeMap;

impl ClaudeProvider {
    pub(super) async fn query_models(
        &self,
        context: OperationContext,
        query: forge_provider_api::catalog::QueryContext,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        let provider = self.clone();
        let payload = query.clone();
        let worker_context = context.clone();
        // Workspace discovery owns a disposable native process; interruption must collect it.
        let cleanup = self.cleanup.scope();
        let interrupt_cleanup = cleanup.clone();
        self.operations
            .models
            .observe(
                context,
                ProviderOperation::ModelList,
                payload,
                async move { provider.list_models(worker_context, query, cleanup).await },
                move |interruption| {
                    interrupt_cleanup.close_admission();
                    Interruption::new(
                        interruption.failure(
                            ProviderOperation::ModelList,
                            ProviderPhase::Observation,
                            FailureDisposition::Unchanged,
                        ),
                        async move { interrupt_cleanup.shutdown().await },
                    )
                },
            )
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
                self.validate_runtime(&context).await?;
                let result = crate::transport::conversation::workspace_models(
                    &*self.launcher,
                    &workspace.workspace,
                    &cleanup,
                )
                .await;
                let collected = cleanup.shutdown().await;
                match (result, collected) {
                    (Ok(models), Ok(())) => Ok(models),
                    (Err(cause), Ok(())) => Err(cause),
                    (Ok(_), Err(cleanup)) => Err(cleanup),
                    (Err(cause), Err(cleanup)) => Err(ProviderError::PreparationCleanup {
                        cause: Box::new(cause),
                        cleanup: Box::new(cleanup),
                    }),
                }
            }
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
        let loaded = session.conversation.skills().await;
        let selection = session.selection.lock().await;
        let mut skills = selection.skills.clone();
        let disabled = selection
            .skill_overrides
            .iter()
            .filter(|(_, enabled)| !**enabled)
            .map(|(name, _)| name.clone());
        for name in loaded.into_iter().chain(disabled) {
            if !skills.iter().any(|skill| skill.name == name) {
                skills.push(SkillDefinition {
                    resource_id: None,
                    scope: None,
                    path: None,
                    name,
                    description: String::new(),
                    user_invocable: true,
                    source: None,
                    argument_hint: None,
                    enabled: true,
                });
            }
        }
        for skill in &mut skills {
            if let Some(enabled) = selection.skill_overrides.get(&skill.name) {
                skill.enabled = *enabled;
            }
        }
        Ok(skills)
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
        let selection = session.selection.lock().await;
        let mut definitions = BTreeMap::new();
        for launch in &selection.mcp {
            use forge_provider_api::session::McpTransport;
            let mut definition = mcp_definition(&launch.name);
            definition.transport = match &launch.transport {
                McpTransport::Stdio { .. } => McpTransportKind::Stdio,
                McpTransport::Http { .. } => McpTransportKind::Http,
                McpTransport::Sse { .. } => McpTransportKind::Sse,
            };
            definitions.insert(launch.name.clone(), definition);
        }
        // Claude omits denied servers from its status reply. Retain their picker rows.
        for (name, enabled) in &selection.mcp_overrides {
            if !enabled && name != crate::tools::targets::HOST_TOOL_SERVER {
                let definition = definitions
                    .entry(name.clone())
                    .or_insert_with(|| mcp_definition(name));
                definition.enabled = false;
                definition.status = McpStatus::Disabled;
            }
        }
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
