use super::{McpDefinition, McpStatus, Provider, ProviderError};
use crate::error::Result;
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
    for row in &mut configured {
        row.resource_id.get_or_insert_with(|| {
            format!("native:{}:{}", provider.descriptor().kind, row.name)
        });
    }
    if let Some(name) = &details {
        configured.retain(|row| row.name == *name);
    }
    if !configured.is_empty() && !configured.iter().any(can_observe) && details.is_some() {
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
        Ok(observed) => {
            let mut rows = merge_configured(configured, observed);
            for row in &mut rows {
                row.resource_id.get_or_insert_with(|| {
                    format!("native:{}:{}", provider.descriptor().kind, row.name)
                });
            }
            Ok(rows)
        }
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
    let mut rows: Vec<_> = configured
        .into_iter()
        .map(|mut row| {
            let observation = observed.remove(&row.name);
            if !can_observe(&row) {
                return row;
            }
            match observation {
                Some(live) => {
                    row.enabled = live.enabled;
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
        .collect();
    rows.extend(observed.into_values());
    rows.sort_by(|left, right| left.name.cmp(&right.name));
    rows
}
