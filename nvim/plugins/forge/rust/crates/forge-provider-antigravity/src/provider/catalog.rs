use super::{AcpProvider, runtime_unavailable};
use crate::AcpKind;
use crate::callbacks::AcpCallbacks;
use agent_client_protocol::v1::schema as acp;
use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
use forge_provider_api::catalog::{
    McpDefinition, McpQuery, McpStatus, McpTransportKind, QueryContext,
};
use forge_provider_api::retained_operation::{Interruption, without_cleanup};
use forge_provider_api::{
    FailureDisposition, OperationContext, ProviderError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};
use std::sync::Arc;

impl AcpProvider {
    async fn list_models(
        &self,
        request: forge_provider_api::catalog::QueryContext,
        cleanup: forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        let binding = match request {
            forge_provider_api::catalog::QueryContext::Binding(binding) => binding,
            forge_provider_api::catalog::QueryContext::Workspace(workspace) => {
                return self
                    .model_catalog
                    .get_or_load(self.workspace_models(&workspace.workspace, &cleanup))
                    .await;
            }
        };
        let thread = self.binding(&binding, ProviderOperation::ModelList)?;
        thread
            .native
            .callbacks()
            .ensure_admission(ProviderOperation::ModelList)?;
        Ok(thread.native.models().await)
    }

    /// Run only the bundled CLI's catalog subcommands. A custom ACP peer need not
    /// support them, and a binding must never fall back to the host's workspace.
    async fn catalog_output(
        &self,
        context: &OperationContext,
        query: &QueryContext,
        operation: ProviderOperation,
    ) -> Result<Option<String>, ProviderError> {
        let output = match query {
            QueryContext::Binding(binding) => {
                let thread = self.binding(binding, operation)?;
                thread.native.callbacks().ensure_admission(operation)?;
                let Some(launch) = thread.native.cli_launch() else {
                    return Ok(None);
                };
                let output = launch
                    .query(
                        operation,
                        context,
                        thread.native.callbacks().admission_closed(),
                        &thread.cleanup,
                    )
                    .await?;
                thread.native.callbacks().ensure_admission(operation)?;
                output
            }
            QueryContext::Workspace(workspace) => {
                if self.connector.is_some() {
                    return Ok(None);
                }
                let runtime = self
                    .runtime
                    .resolve()
                    .map_err(|error| runtime_unavailable(operation, error))?;
                let launch = crate::AcpLaunch {
                    connector: None,
                    process_owner: None,
                    command: &runtime.command,
                    environment: &runtime.environment,
                    workspace: &workspace.workspace,
                    profile: None,
                };
                let Some(launch) = crate::transport::AcpCliLaunch::from_acp(&launch) else {
                    return Ok(None);
                };
                launch
                    .query(operation, context, std::future::pending(), &self.cleanup)
                    .await?
            }
        };
        output
            .map(|bytes| {
                String::from_utf8(bytes)
                    .map_err(|_| ProviderError::failure(operation, ProviderErrorKind::Protocol))
            })
            .transpose()
    }

    /// The CLI reports configured servers only. Never infer readiness or tools
    /// from enabled status, or retain the command column, which can contain secrets.
    async fn list_mcp(
        &self,
        context: &OperationContext,
        query: McpQuery,
    ) -> Result<Vec<McpDefinition>, ProviderError> {
        let output = self
            .catalog_output(context, query.context(), ProviderOperation::McpList)
            .await?
            .ok_or(UnsupportedCapabilityError(ProviderFeature::McpCatalog))?;
        let mut definitions = parse_servers(&output)?;
        if let McpQuery::Details { name, .. } = query {
            definitions.retain(|server| server.name == name);
        }
        Ok(definitions)
    }

    /// Read the model catalog for a workspace that has no live binding.
    ///
    /// ACP publishes models only in a session response. Discovery opens a disposable session
    /// without configuring MCP servers or supplying instructions, and collects its private profile.
    async fn workspace_models(
        &self,
        workspace: &str,
        cleanup: &forge_provider_runtime::resource_cleanup::ResourceCleanup,
    ) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
        let runtime = self
            .runtime
            .resolve()
            .map_err(|error| runtime_unavailable(ProviderOperation::ModelList, error))?;
        let profile = cleanup.retain_profile(crate::profile::discovery(&self.runtime_root)?);
        let requirement = crate::thread::runtime_requirement(self.kind, &runtime.command);
        let connection = crate::AcpConnection::launch_retained(
            crate::AcpLaunch {
                connector: self.connector.as_deref(),
                process_owner: None,
                command: &runtime.command,
                environment: &runtime.environment,
                workspace,
                profile: (self.kind == AcpKind::Antigravity).then_some(profile.path()),
            },
            Arc::new(AcpCallbacks::new_binding(
                self.kind,
                self.admission.clone(),
                workspace.to_owned(),
            )),
            cleanup,
        )
        .await
        .map_err(|error| {
            crate::thread::launch_failure(&requirement, ProviderOperation::ModelList, error)
        })?;
        let result = async {
            let initialized = crate::thread::initialize(
                &connection,
                &requirement,
                ProviderOperation::ModelList,
            )
            .await?;
            let parameter = acp::NewSessionRequest::new(workspace);
            let thread = connection
                .request_decoded("session/new", parameter)
                .await
                .map_err(|error| crate::error::acp(error, ProviderOperation::ModelList))?;
            let vision = initialized.agent_capabilities.prompt_capabilities.image;
            let thread = thread.map_err(|source| {
                ProviderError::failure(ProviderOperation::ModelList, ProviderErrorKind::Protocol)
                    .with_source(source)
            })?;
            Ok(crate::models::decode_model_catalog(&thread, vision))
        }
        .await;
        let collected = cleanup.shutdown().await;
        match (result, collected) {
            (Ok(models), Ok(())) => Ok(models),
            (Err(cause), Ok(())) => Err(cause),
            (Ok(_), Err(cleanup)) => Err(cleanup),
            (Err(cause), Err(cleanup)) => Err(ProviderError::OperationAndCleanupFailed {
                cause: Box::new(cause),
                cleanup: Box::new(cleanup),
            }),
        }
    }
}

/// Read the columns preceding COMMAND/URL. Refuse unknown table layouts rather
/// than treating an error message as a list of servers.
fn parse_servers(output: &str) -> Result<Vec<McpDefinition>, ProviderError> {
    let malformed =
        || ProviderError::failure(ProviderOperation::McpList, ProviderErrorKind::Protocol);
    let mut lines = output
        .lines()
        .map(str::trim)
        .filter(|line| !line.is_empty());
    let Some(header) = lines.next() else {
        return Ok(Vec::new());
    };
    if header == "No MCP servers configured." && lines.next().is_none() {
        return Ok(Vec::new());
    }
    if !header
        .split_whitespace()
        .eq(["NAME", "TYPE", "STATUS", "COMMAND/URL"])
    {
        return Err(malformed());
    }
    let mut servers = Vec::new();
    for line in lines {
        let mut columns = line.split_whitespace();
        let name = columns.next().ok_or_else(malformed)?;
        let transport = match columns.next().ok_or_else(malformed)? {
            "stdio" => McpTransportKind::Stdio,
            "http" => McpTransportKind::Http,
            "sse" => McpTransportKind::Sse,
            _ => McpTransportKind::Unknown,
        };
        let enabled = match columns.next() {
            Some("enabled") => true,
            Some("disabled") => false,
            _ => return Err(malformed()),
        };
        servers.push(McpDefinition {
            resource_id: Some(format!("native:antigravity:{name}")),
            scope: None,
            source_path: None,
            name: name.to_owned(),
            transport,
            enabled,
            status: if enabled {
                McpStatus::Unavailable
            } else {
                McpStatus::Disabled
            },
            status_detail: None,
            token_count: None,
            token_estimated: false,
            tools: Vec::new(),
            tool_error: None,
        });
    }
    Ok(servers)
}

pub(super) async fn model_list(
    adapter: &AcpProvider,
    context: OperationContext,
    query: forge_provider_api::catalog::QueryContext,
) -> Result<Vec<forge_provider_api::ProviderModel>, ProviderError> {
    let provider = adapter.clone();
    let payload = query.clone();
    // Workspace discovery owns a disposable native process; interruption must collect it.
    let cleanup = adapter.cleanup.scope();
    let interrupt_cleanup = cleanup.clone();
    adapter
        .operations
        .models
        .observe(
            context,
            ProviderOperation::ModelList,
            payload,
            async move { provider.list_models(query, cleanup).await },
            move |interruption| {
                interrupt_cleanup.close_admission();
                Interruption::new(
                    interruption.failure(
                        ProviderOperation::ModelList,
                        ProviderPhase::ReadingResult,
                        FailureDisposition::Unchanged,
                    ),
                    async move { interrupt_cleanup.shutdown().await },
                )
            },
        )
        .await
}

pub(super) async fn mcp_list(
    adapter: &AcpProvider,
    context: OperationContext,
    query: forge_provider_api::catalog::McpQuery,
) -> Result<Vec<forge_provider_api::catalog::McpDefinition>, ProviderError> {
    let worker = context.clone();
    let provider = adapter.clone();
    let payload = query.clone();
    adapter
        .operations
        .mcp
        .observe(
            context,
            ProviderOperation::McpList,
            payload,
            async move { provider.list_mcp(&worker, query).await },
            without_cleanup(
                ProviderOperation::McpList,
                ProviderPhase::ReadingResult,
                FailureDisposition::Unchanged,
            ),
        )
        .await
}

#[cfg(test)]
mod tests {
    use super::*;

    /// ACP peers cannot supply the CLI-only table. Keep launch columns and
    /// malformed lines out of both catalog metadata and user-facing errors.
    #[test]
    fn mcp_listing_separates_disabled_state_from_runtime_status() {
        let header = "NAME  TYPE  STATUS  COMMAND/URL";
        let servers = parse_servers(&format!(
            "{header}\r\ncanvas  stdio  enabled   paint --palette blue\r\nink  http  disabled  https://ink.invalid\r\n"
        )).unwrap();
        assert_eq!(servers.len(), 2);
        assert_eq!(servers[0].name, "canvas");
        assert_eq!(servers[0].status, McpStatus::Unavailable);
        assert_eq!(servers[1].transport, McpTransportKind::Http);
        assert_eq!(servers[1].status, McpStatus::Disabled);
        assert!(!servers[1].enabled);
        assert!(
            parse_servers("No MCP servers configured.")
                .unwrap()
                .is_empty()
        );
        let error = parse_servers(&format!("{header}\nink http unknown private-path")).unwrap_err();
        assert!(!error.to_string().contains("private-path"));
    }
}
