use super::request::SdkRequest;
use anyhow::{Context, Result};
use forge_provider_api::SanitizedMessage;
use futures_util::{FutureExt, StreamExt, stream};
use github_copilot_sdk::rpc::{McpDisableRequest, McpStartServerRequest};
use github_copilot_sdk::session_events::McpServerStatus;
use serde_json::{Value, json};
use std::collections::HashMap;
use std::sync::Arc;

/// Disable every enabled server outside the selected set before the binding is exposed.
///
/// These are bounded native configuration calls, so they run under the open deadline; failure to
/// enforce the selected server set rejects the session.
pub async fn exclude_unselected<'a>(
    session: &Arc<super::handle::CopilotSession>,
    selected: impl Iterator<Item = &'a str> + Clone,
) -> Result<()> {
    let session = &session.inner;
    super::operation::wait(async {
        let loaded = session
            .rpc()
            .mcp()
            .list_configured()
            .trace_request("session.mcp.listConfigured")
            .await
            .context("inspect Copilot MCP selection")?;
        for server in loaded.servers.iter().filter(|server| {
            server.enabled && !selected.clone().any(|name| name == server.name.as_str())
        }) {
            session
                .rpc()
                .mcp()
                .disable(McpDisableRequest {
                    server_name: server.name.clone(),
                })
                .trace_request("session.mcp.disable")
                .await
                .with_context(|| {
                    format!("exclude unselected Copilot MCP server {}", server.name)
                })?;
        }
        let verified = session
            .rpc()
            .mcp()
            .list_configured()
            .trace_request("session.mcp.listConfigured")
            .await
            .context("verify excluded Copilot MCP servers")?;
        anyhow::ensure!(
            verified.servers.iter().all(|server| !server.enabled
                || selected.clone().any(|name| name == server.name.as_str())),
            "Copilot retained an unselected enabled MCP server"
        );
        Ok::<_, anyhow::Error>(())
    })
    .await
    .context("Copilot MCP selection verification timed out")
    .and_then(|result| result)
}

/// Put every selected server's start request on the wire, then settle them in the returned future.
///
/// Native startup waits for each server's handshake, which a slow or hung server can hold for the
/// runtime's own startup bound. Callers therefore settle the returned future after the binding
/// opens, outside any host operation deadline; until it settles, the catalog reports the servers'
/// live native status.
///
/// The SDK commits a request frame on its first poll, so this synchronous pass sends every start
/// before the binding can accept input: a hung server cannot delay another server's start, and
/// Copilot's foreground load already exists when accepted input releases it through
/// [`super::handle::CopilotSession::release_mcp_loading`].
pub fn start_selected(
    binding: Arc<super::handle::CopilotSession>,
    launch: Vec<(String, serde_json::Map<String, Value>)>,
) -> impl std::future::Future<Output = HashMap<String, String>> + Send + 'static {
    let selected = launch
        .iter()
        .map(|(name, _)| name.clone())
        .collect::<Vec<_>>();
    let mut startup = launch
        .into_iter()
        .map(|(name, payload)| {
            let request = launch_request(name, payload);
            let session = binding.inner.clone();
            async move {
                let name = request.server_name.clone();
                // The first poll runs inside the open operation, whose deadline must not bound a
                // startup the native runtime already bounds; the request is awaited unwrapped.
                let result = session
                    .rpc()
                    .mcp()
                    .start_server(request)
                    .trace_request("session.mcp.startServer")
                    .await;
                (name, result)
            }
        })
        .collect::<stream::FuturesUnordered<_>>();
    let mut settled = Vec::new();
    while let Some(Some(result)) = startup.next().now_or_never() {
        settled.push(result);
    }
    async move {
        settled.extend(startup.collect::<Vec<_>>().await);
        let mut failure = settled
            .into_iter()
            .filter_map(|(name, result)| {
                let error = result.err()?;
                let detail = rpc_error_detail(&error)
                    .map(String::from)
                    .unwrap_or_else(|| error.kind().to_string());
                Some((name, detail))
            })
            .collect::<HashMap<_, _>>();
        if let Err(error) = verify_selected(&binding, &selected, &mut failure).await {
            let detail = error
                .downcast_ref::<github_copilot_sdk::Error>()
                .and_then(rpc_error_detail)
                .map(String::from)
                .unwrap_or_else(|| error.to_string());
            for name in selected {
                failure.entry(name).or_insert_with(|| detail.clone());
            }
        }
        failure
    }
}

/// Reconcile startup results with the verified native status of every selected server.
async fn verify_selected(
    binding: &Arc<super::handle::CopilotSession>,
    selected: &[String],
    failure: &mut HashMap<String, String>,
) -> Result<()> {
    let session = &binding.inner;
    // Startup can re-enable servers natively; enforce the selected set again before reading status.
    exclude_unselected(binding, selected.iter().map(String::as_str)).await?;
    let verified = super::operation::wait(
        session
            .rpc()
            .mcp()
            .list_configured()
            .trace_request("session.mcp.listConfigured"),
    )
    .await
    .context("Copilot MCP status inspection timed out")?
    .context("inspect Copilot MCP status")?;
    for name in selected {
        match verified.servers.iter().find(|server| &server.name == name) {
            Some(server) if server.enabled && server.live.status == McpServerStatus::Connected => {
                failure.remove(name);
            }
            Some(server) if !server.enabled => {
                failure
                    .entry(name.clone())
                    .or_insert_with(|| "Copilot MCP server is disabled".into());
            }
            Some(server)
                if matches!(
                    server.live.status,
                    McpServerStatus::Failed
                        | McpServerStatus::Disabled
                        | McpServerStatus::NotConfigured
                ) =>
            {
                failure.entry(name.clone()).or_insert_with(|| {
                    server
                        .live
                        .error
                        .as_deref()
                        .and_then(SanitizedMessage::mcp_detail)
                        .map(String::from)
                        .unwrap_or_else(|| "MCP server reported a failed state".to_owned())
                });
            }
            None => {
                failure
                    .entry(name.clone())
                    .or_insert_with(|| "Copilot MCP server was not registered".into());
            }
            _ => {}
        }
    }
    Ok(())
}

/// Extract the SDK's display message without including the RPC code or response data.
pub(super) fn rpc_error_detail(error: &github_copilot_sdk::Error) -> Option<SanitizedMessage> {
    let message = error.message()?;
    let reason = message
        .strip_prefix("Request ")
        .and_then(|request| request.split_once(" failed with message: "))
        .map_or(message, |(_, reason)| reason);
    SanitizedMessage::mcp_detail(reason)
}

/// Create one selected server's startup request with an explicit default tool set.
fn launch_request(
    name: String,
    mut payload: serde_json::Map<String, Value>,
) -> McpStartServerRequest {
    payload.entry("tools").or_insert_with(|| json!(["*"]));
    McpStartServerRequest {
        server_name: name,
        config: Some(Value::Object(payload)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mcp_rpc_detail_keeps_the_native_reason() {
        let error = github_copilot_sdk::Error::with_message(
            github_copilot_sdk::ErrorKind::Rpc { code: -32603 },
            "Request session.mcp.startServer failed with message: handshake closed\nprocess exited",
        );
        assert_eq!(
            rpc_error_detail(&error).unwrap().as_str(),
            "handshake closed process exited"
        );
    }

    #[test]
    fn launch_defaults_to_all_tools_and_retains_explicit_tools() {
        let mut config = serde_json::Map::new();
        config.insert("command".into(), "server".into());
        let implicit = launch_request("sample".into(), config.clone());
        assert_eq!(implicit.server_name, "sample");
        assert_eq!(
            implicit.config,
            Some(json!({"command": "server", "tools": ["*"]}))
        );

        config.insert("tools".into(), json!(["search"]));
        let explicit = launch_request("sample".into(), config);
        assert_eq!(
            explicit.config,
            Some(json!({"command": "server", "tools": ["search"]}))
        );
    }
}
