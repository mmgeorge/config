use super::{McpDefinition, McpStatus, Provider, ProviderError};
use anyhow::Result;
use forge_provider_api::SanitizedMessage;
use forge_provider_api::catalog::{McpQuery, QueryContext};

/// Read current binding observations without delaying status behind detail requests.
pub(crate) async fn snapshot(
    provider: &Provider,
    context: QueryContext,
    configured: Option<Vec<McpDefinition>>,
    details: Option<String>,
) -> Result<Vec<McpDefinition>> {
    let mut configured = match configured {
        Some(servers) => servers,
        None => {
            provider
                .mcp_list(McpQuery::Configured(context.clone()))
                .await?
        }
    };
    if let Some(name) = &details {
        configured.retain(|row| row.name == *name);
    }
    if !configured.iter().any(can_observe) {
        return Ok(configured);
    }
    let integration = &provider.descriptor().capability.integration;
    if matches!(context, QueryContext::Workspace(_)) || !integration.mcp_runtime_status {
        return Ok(without_observation(configured));
    }
    let query = match details {
        Some(name) if integration.mcp_tool_catalog => McpQuery::Details { context, name },
        Some(_) => {
            for row in configured.iter_mut().filter(|row| can_observe(row)) {
                row.tool_error =
                    SanitizedMessage::mcp_detail("The provider does not report MCP tools");
            }
            return Ok(configured);
        }
        None => McpQuery::Observed(context),
    };
    match provider.mcp_list(query).await {
        Ok(observed) => Ok(merge_configured(configured, observed)),
        Err(ProviderError::Unsupported(_)) => Ok(without_observation(configured)),
        Err(error) => Err(error.into()),
    }
}

/// Keep disabled rows and preparation diagnostics outside runtime discovery.
fn can_observe(row: &McpDefinition) -> bool {
    row.enabled
        && match row.status {
            McpStatus::Disabled | McpStatus::Failed | McpStatus::NeedsAuthentication => false,
            McpStatus::Unavailable => row.status_detail.is_none(),
            McpStatus::Connected | McpStatus::Loading => true,
        }
}

/// Describe configured servers when the queried provider cannot observe readiness or tools.
fn without_observation(configured: Vec<McpDefinition>) -> Vec<McpDefinition> {
    status_without_observation(
        configured,
        McpStatus::Unavailable,
        "The provider does not report MCP readiness here",
    )
}

/// Overlay the query result while preserving per-server preparation evidence.
fn status_without_observation(
    mut configured: Vec<McpDefinition>,
    status: McpStatus,
    detail: &str,
) -> Vec<McpDefinition> {
    let detail = SanitizedMessage::mcp_detail(detail);
    for row in configured.iter_mut().filter(|row| can_observe(row)) {
        row.status = status;
        row.status_detail = detail.clone();
    }
    configured
}

/// Merge runtime observations without replacing shared resource identity, selection, or preparation errors.
fn merge_configured(
    configured: Vec<McpDefinition>,
    observed: Vec<McpDefinition>,
) -> Vec<McpDefinition> {
    let mut observed: std::collections::HashMap<_, _> = observed
        .into_iter()
        .map(|row| (row.name.clone(), row))
        .collect();
    configured
        .into_iter()
        .map(|mut row| {
            if !can_observe(&row) {
                return row;
            }
            match observed.remove(&row.name) {
                Some(live) => {
                    row.status = live.status;
                    row.status_detail = live.status_detail;
                    row.token_count = live.token_count;
                    row.token_estimated = live.token_estimated;
                    row.tools = live.tools;
                    row.tool_error = live.tool_error;
                }
                None => {
                    row.status = McpStatus::Unavailable;
                    row.status_detail = Some(
                        SanitizedMessage::new("Provider did not report this configured MCP server")
                            .expect("static diagnostic is nonempty"),
                    );
                }
            }
            row
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::provider::test_support::{EventFixtureProvider, ProviderTestSession};
    use forge_provider_api::catalog::{McpTransportKind, WorkspaceContext};

    /// Keep skipped, disabled, and unobservable servers honest before and after native open.
    #[tokio::test]
    async fn mcp_configured_only_refresh_preserves_current_preparation() {
        let provider_id = forge_provider_fixtures::catalog()
            .select("antigravity")
            .unwrap();
        let descriptor = forge_provider_fixtures::catalog()
            .descriptor(&provider_id)
            .unwrap();
        let native = EventFixtureProvider::new(descriptor, |_, _, _, _| async {
            Err(ProviderError::Cancelled)
        });
        let session = ProviderTestSession::from_native(native).unwrap();
        let provider = session.provider_handle();
        let workspace = QueryContext::Workspace(WorkspaceContext {
            workspace: "workspace".into(),
        });
        let missing_command = SanitizedMessage::new("Executable missing").unwrap();
        let missing = McpDefinition {
            status_detail: Some(missing_command.clone()),
            ..server("repairable", McpStatus::Unavailable)
        };
        let selected = server("selected", McpStatus::Loading);
        let disabled = McpDefinition {
            enabled: false,
            ..server("disabled", McpStatus::Disabled)
        };

        let rows = snapshot(
            &provider,
            workspace.clone(),
            Some(vec![missing, selected.clone(), disabled.clone()]),
            None,
        )
        .await
        .unwrap();
        assert_eq!(rows[0].status_detail, Some(missing_command));
        assert_eq!(rows[1].status, McpStatus::Unavailable);
        assert_eq!(rows[2], disabled);

        let repaired = server("repairable", McpStatus::Loading);
        let refreshed = snapshot(
            &provider,
            workspace,
            Some(vec![repaired.clone(), selected.clone()]),
            None,
        )
        .await
        .unwrap();
        assert_eq!(refreshed[0].status, McpStatus::Unavailable);
        assert_eq!(refreshed[0].status_detail, refreshed[1].status_detail);

        let bound = QueryContext::Binding(forge_provider_api::BindingId::new("binding").unwrap());
        let snapshot = snapshot(&provider, bound, Some(vec![repaired, selected]), None)
            .await
            .unwrap();
        assert_eq!(snapshot, refreshed);
    }

    /// Continue to accept readiness updates when a configured row carries no observation.
    #[test]
    fn mcp_configured_unavailable_without_detail_accepts_readiness() {
        let configured = server("selected", McpStatus::Unavailable);
        let observed = server("selected", McpStatus::Connected);
        let snapshot = merge_configured(vec![configured], vec![observed]);
        assert_eq!(snapshot[0].status, McpStatus::Connected);
    }

    /// Make a normalized configured or observed row for the discovery tests.
    fn server(name: &str, status: McpStatus) -> McpDefinition {
        McpDefinition {
            resource_id: Some(name.to_owned()),
            scope: None,
            source_path: None,
            name: name.to_owned(),
            transport: McpTransportKind::Stdio,
            enabled: true,
            status,
            status_detail: None,
            token_count: None,
            token_estimated: false,
            tools: Vec::new(),
            tool_error: None,
        }
    }
}
