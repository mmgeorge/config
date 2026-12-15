//! Discover models, skills and MCP servers.

use super::ClaudeProvider;
use crate::transport::wire::control::OutboundControl;
use forge_provider_api::retained_operation::{Interruption, without_cleanup};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::failure;
use forge_provider_runtime::resource_cleanup::ResourceCleanup;
use std::collections::HashMap;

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
        Ok(session.selection.lock().await.skills.clone())
    }

    async fn list_mcp(
        &self,
        query: forge_provider_api::catalog::McpQuery,
    ) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
        use crate::transport::wire::control::{McpConnectionStatus, McpStatusResponse};
        use forge_provider_api::catalog::{McpQuery, McpStatus};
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
        let mut definitions = mcp_definitions(&*session.selection.lock().await);
        let details = match query {
            McpQuery::Configured(_) => return Ok(definitions),
            McpQuery::Observed(_) => None,
            McpQuery::Details { name, .. } => Some(name),
        };
        if let Some(name) = &details {
            definitions.retain(|row| row.name == *name);
        }
        let reply = session
            .conversation
            .request(ProviderOperation::McpList, OutboundControl::McpStatus {})
            .await?;
        let reply: McpStatusResponse = reply.map_err(|error| {
            failure(ProviderOperation::McpList, ProviderFailureKind::Protocol).with_source(error)
        })?;
        let mut observed: HashMap<_, _> = reply
            .mcp_servers
            .into_iter()
            .map(|row| (row.name.clone(), row))
            .collect();
        for definition in &mut definitions {
            let Some(row) = observed.remove(&definition.name) else {
                definition.status = McpStatus::Unavailable;
                continue;
            };
            definition.status = match row.status {
                McpConnectionStatus::Connected => McpStatus::Connected,
                McpConnectionStatus::Failed => McpStatus::Failed,
                McpConnectionStatus::NeedsAuth => McpStatus::NeedsAuthentication,
                McpConnectionStatus::Pending => McpStatus::Loading,
                McpConnectionStatus::Disabled => McpStatus::Disabled,
                McpConnectionStatus::Unknown => McpStatus::Unavailable,
            };
            definition.status_detail = row
                .error
                .as_ref()
                .and_then(forge_provider_runtime::error::McpError::detail);
            if details.is_some() {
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
        Ok(definitions)
    }
}

fn mcp_definitions(
    selection: &forge_provider_api::session::ResourceSelection,
) -> Vec<forge_provider_api::catalog::McpDefinition> {
    selection
        .mcp
        .iter()
        .map(|launch| forge_provider_api::catalog::McpDefinition {
            resource_id: None,
            scope: None,
            source_path: None,
            name: launch.name.clone(),
            transport: match &launch.transport {
                forge_provider_api::session::McpTransport::Stdio { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Stdio
                }
                forge_provider_api::session::McpTransport::Http { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Http
                }
                forge_provider_api::session::McpTransport::Sse { .. } => {
                    forge_provider_api::catalog::McpTransportKind::Sse
                }
            },
            enabled: true,
            status: forge_provider_api::catalog::McpStatus::Loading,
            status_detail: None,
            token_count: None,
            token_estimated: false,
            tools: Vec::new(),
            tool_error: None,
        })
        .collect()
}
