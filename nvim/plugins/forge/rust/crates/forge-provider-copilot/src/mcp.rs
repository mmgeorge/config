use crate::failure::{Context, Result};
use copilot_sdk::rpc::{McpDisableRequest, McpEnableRequest};
use copilot_sdk::session_events::McpServerStatus;
use forge_provider_api::{SanitizedMessage, catalog::McpStatus};
use forge_provider_runtime::running_operation;
use serde::Deserialize;
use std::collections::HashMap;

/// Keep readiness with the native session that received the event, independent of turn intake.
#[derive(Default)]
pub(super) struct StatusMap {
    rows: HashMap<String, (McpStatus, Option<SanitizedMessage>)>,
}

impl StatusMap {
    /// Apply a native update to its server without replacing statuses for other servers.
    pub(super) fn apply(&mut self, event: &copilot_sdk::SessionEvent) {
        let kind = event.event_type.as_str();
        let data = &event.data;
        if kind == "session.mcp_servers_loaded" {
            if let Ok(loaded) =
                copilot_sdk::session_events::SessionMcpServersLoadedData::deserialize(data)
            {
                for server in loaded.servers {
                    self.rows.insert(
                        server.name,
                        (
                            readiness(&server.status),
                            server
                                .error
                                .as_deref()
                                .and_then(SanitizedMessage::mcp_detail),
                        ),
                    );
                }
            }
            return;
        }
        #[derive(serde::Deserialize)]
        #[serde(rename_all = "camelCase")]
        struct Server<'a> {
            server_name: &'a str,
        }
        let Ok(Server { server_name: name }) = serde::Deserialize::deserialize(data) else {
            return;
        };
        let (status, error) = match kind {
            "session.mcp_server_status_changed" => {
                let Ok(change) =
                    copilot_sdk::session_events::SessionMcpServerStatusChangedData::deserialize(
                        data,
                    )
                else {
                    return;
                };
                (
                    readiness(&change.status),
                    change
                        .error
                        .as_deref()
                        .and_then(SanitizedMessage::mcp_detail),
                )
            }
            "session.mcp_server_removed" => (McpStatus::Unavailable, None),
            "mcp.oauth_required" | "mcp.headers_refresh_required" => (
                McpStatus::NeedsAuthentication,
                SanitizedMessage::mcp_detail("Credentials required"),
            ),
            "session.mcp_server_needs_reconnect" => (
                McpStatus::Unavailable,
                SanitizedMessage::mcp_detail("Reconnect required"),
            ),
            _ => return,
        };
        self.rows.insert(name.to_owned(), (status, error));
    }

    /// Prefer pushed events over racing list replies. Never cache a pending list response.
    pub(super) fn from_provider_status(
        &self,
        name: &str,
        status: &McpServerStatus,
        error: Option<&str>,
    ) -> (McpStatus, Option<SanitizedMessage>) {
        self.rows.get(name).cloned().unwrap_or_else(|| {
            (
                readiness(status),
                error.and_then(SanitizedMessage::mcp_detail),
            )
        })
    }
}

fn readiness(status: &McpServerStatus) -> McpStatus {
    match status {
        McpServerStatus::Connected => McpStatus::Connected,
        McpServerStatus::Failed => McpStatus::Failed,
        McpServerStatus::NeedsAuth => McpStatus::NeedsAuthentication,
        McpServerStatus::Pending => McpStatus::Loading,
        McpServerStatus::Disabled | McpServerStatus::NotConfigured => McpStatus::Disabled,
        McpServerStatus::Stopped | McpServerStatus::Unknown => McpStatus::Unavailable,
    }
}

pub(super) fn scope(
    source: &copilot_sdk::session_events::McpServerSource,
) -> Option<forge_provider_api::catalog::ResourceScope> {
    use copilot_sdk::session_events::McpServerSource;
    use forge_provider_api::catalog::ResourceScope;
    match source {
        McpServerSource::Workspace => Some(ResourceScope::Workspace),
        McpServerSource::User => Some(ResourceScope::Global),
        _ => None,
    }
}

/// Apply only session-local choices and reject a binding that failed to enforce them.
pub(crate) async fn apply_overrides(
    binding: &super::thread::CopilotThread,
    overrides: &std::collections::BTreeMap<String, bool>,
    isolated: bool,
) -> Result<()> {
    running_operation::wait(async {
        let rpc = binding.sdk_session.rpc();
        let mcp = rpc.mcp();
        let loaded =
            crate::transport::request::typed("session.mcp.listConfigured", mcp.list_configured())
                .await
                .context("inspect Copilot MCP configuration")?;
        for server in &loaded.servers {
            let enabled = if isolated {
                false
            } else if let Some(&enabled) = overrides.get(&server.name) {
                enabled
            } else {
                continue;
            };
            if server.enabled == enabled {
                continue;
            }
            if enabled {
                crate::transport::request::typed(
                    "session.mcp.enable",
                    mcp.enable(McpEnableRequest {
                        expected_installation_id: None,
                        server_name: server.name.clone(),
                    }),
                )
                .await
                .context("enable Copilot MCP server")?;
            } else {
                crate::transport::request::typed(
                    "session.mcp.disable",
                    mcp.disable(McpDisableRequest {
                        expected_installation_id: None,
                        server_name: server.name.clone(),
                    }),
                )
                .await
                .context("disable Copilot MCP server")?;
            }
        }
        let verified =
            crate::transport::request::typed("session.mcp.listConfigured", mcp.list_configured())
                .await
                .context("verify Copilot MCP overrides")?;
        if isolated {
            crate::failure::ensure!(
                verified.servers.iter().all(|server| !server.enabled),
                "Copilot retained an enabled MCP server in an isolated session"
            );
        } else {
            for (name, enabled) in overrides {
                if !loaded.servers.iter().any(|server| server.name == *name) {
                    continue;
                }
                let reported_enabled = verified
                    .servers
                    .iter()
                    .any(|server| server.name == *name && server.enabled);
                crate::failure::ensure!(
                    reported_enabled == *enabled,
                    "Copilot did not apply MCP override for {name}"
                );
            }
        }
        Ok::<_, crate::CopilotError>(())
    })
    .await
    .context("Copilot MCP override verification timed out")
    .and_then(|result| result)
}

/// Extract the SDK's display message without including the RPC code or response data.
pub(super) fn rpc_error_detail(error: &copilot_sdk::Error) -> Option<SanitizedMessage> {
    super::error::sdk_message(error).and_then(SanitizedMessage::mcp_detail)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mcp_status_events_publish_independently_and_win_over_the_seed() {
        #[derive(serde::Serialize)]
        struct Server {
            name: &'static str,
            status: &'static str,
        }
        #[derive(serde::Serialize)]
        struct Servers {
            servers: [Server; 2],
        }
        #[derive(serde::Serialize)]
        #[serde(rename_all = "camelCase")]
        struct Status {
            server_name: &'static str,
            #[serde(skip_serializing_if = "Option::is_none")]
            status: Option<&'static str>,
        }
        let mut statuses = StatusMap::default();
        statuses.apply(&crate::test_peer::event(
            "mcp",
            None,
            None,
            "session.mcp_servers_loaded",
            "2026-11-02T00:00:00Z",
            Servers {
                servers: ["a", "b"].map(|name| Server {
                    name,
                    status: "pending",
                }),
            },
        ));
        statuses.apply(&crate::test_peer::event(
            "mcp",
            None,
            None,
            "session.mcp_server_status_changed",
            "2026-11-02T00:00:00Z",
            Status {
                server_name: "a",
                status: Some("connected"),
            },
        ));
        assert_eq!(
            statuses.from_provider_status("a", &McpServerStatus::Pending, None),
            (McpStatus::Connected, None)
        );
        assert_eq!(
            statuses.from_provider_status("b", &McpServerStatus::Connected, None),
            (McpStatus::Loading, None)
        );
        statuses.apply(&crate::test_peer::event(
            "mcp",
            None,
            None,
            "session.mcp_server_removed",
            "2026-11-02T00:00:00Z",
            Status {
                server_name: "a",
                status: None,
            },
        ));
        assert_eq!(
            statuses.from_provider_status("a", &McpServerStatus::Connected, None),
            (McpStatus::Unavailable, None)
        );
    }

    #[test]
    fn mcp_rpc_detail_keeps_the_native_reason() {
        let error = copilot_sdk::Error::with_message(
            copilot_sdk::ErrorKind::Rpc { code: -32603 },
            "Request session.mcp.listTools failed with message: handshake closed\nprocess exited",
        );
        assert_eq!(
            rpc_error_detail(&error).unwrap().as_str(),
            "handshake closed process exited"
        );
    }
}
