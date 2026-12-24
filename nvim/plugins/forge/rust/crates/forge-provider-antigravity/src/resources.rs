use agent_client_protocol::v1::schema::{
    EnvVariable, HttpHeader, McpServer, McpServerHttp, McpServerStdio,
};
use forge_provider_antigravity_definition::mcp_launch_incompatibility;
use forge_provider_api::{
    ProviderError,
    capability::UnsupportedCapabilityError,
    session::{McpTransport, ResourceOverrides},
};

/// Encode admitted MCP launches only after checking native transport limitations.
pub(super) fn mcp_launches(
    operation: forge_provider_api::ProviderOperation,
    selection: &ResourceOverrides,
) -> Result<Vec<McpServer>, ProviderError> {
    let mut names = std::collections::HashSet::with_capacity(selection.mcp.len());
    selection
        .mcp
        .iter()
        .filter(|launch| selection.mcp_overrides.get(&launch.name) != Some(&false))
        .map(|launch| {
            if launch.name == crate::tools::permission::HOST_TOOL_SERVER
                || !names.insert(&launch.name)
            {
                return Err(ProviderError::failure(
                    operation,
                    forge_provider_api::ProviderErrorKind::Rejected,
                ));
            }
            if mcp_launch_incompatibility(launch).is_some() {
                return Err(UnsupportedCapabilityError(
                    forge_provider_api::capability::ProviderFeature::McpLaunchRequirements,
                )
                .into());
            }
            Ok(match &launch.transport {
                McpTransport::Stdio {
                    command,
                    arguments,
                    environment,
                } => McpServer::Stdio(
                    McpServerStdio::new(&launch.name, command)
                        .args(arguments.clone())
                        .env(
                            environment
                                .iter()
                                .map(|(name, value)| EnvVariable::new(name, value))
                                .collect(),
                        ),
                ),
                McpTransport::Http { url, headers } => http_server(&launch.name, url, headers),
                McpTransport::Sse { .. } => unreachable!("launch compatibility excludes SSE"),
            })
        })
        .collect()
}

/// Encode HTTP launches with the same headers for native and host servers.
pub(super) fn http_server(
    name: &str,
    url: &str,
    headers: &std::collections::BTreeMap<String, String>,
) -> McpServer {
    McpServer::Http(
        McpServerHttp::new(name, url).headers(
            headers
                .iter()
                .map(|(name, value)| HttpHeader::new(name, value))
                .collect(),
        ),
    )
}
