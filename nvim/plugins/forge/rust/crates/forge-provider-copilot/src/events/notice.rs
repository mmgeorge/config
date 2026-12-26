use copilot_sdk::{SessionEvent, session_events as native};
use forge_provider_api::{
    AdapterActivity, ProviderErrorKind as Category, ProviderNoticeSeverity as Severity,
    ProviderWarning, ProviderWarningKind, SanitizedMessage, ThreadId, WarningScope,
};

use crate::transport::wire::fields;

const IGNORED_SESSION_INFO_PREFIXES: &[&str] = &["Disabled tools:"];

/// Map a native notice to a thread diagnostic without forwarding its raw payload.
pub(super) fn activity(
    thread_id: &ThreadId,
    severity: Severity,
    category: Category,
    message: impl Into<String>,
) -> Option<AdapterActivity> {
    Some(AdapterActivity::Warning(ProviderWarning {
        scope: WarningScope::Thread {
            thread_id: thread_id.clone(),
        },
        kind: ProviderWarningKind::NativeNotice { category },
        severity,
        message: SanitizedMessage::new(message).ok()?,
    }))
}

/// Keep model, policy, context, and interaction notices separate from turn settlement.
pub(super) fn session(event: &SessionEvent, thread_id: &ThreadId) -> Option<AdapterActivity> {
    use Category::{ContextLimit, Policy, Rejected, Runtime, Unknown};
    use Severity::{Error, Info, Warning};
    let data = &event.data;
    let (severity, category, message) = match event.event_type.as_str() {
        "model.call_failure" => (Warning, Runtime, model_failure(event)),
        "session.info" => {
            let message = fields::<native::SessionInfoData>(data).message;
            if IGNORED_SESSION_INFO_PREFIXES
                .iter()
                .any(|&prefix| message.starts_with(prefix))
            {
                return None;
            }
            (Info, Unknown, message)
        }
        "session.truncation" => (Warning, ContextLimit, truncation(event)),
        "session.context_cleared" => {
            let cleared: ContextCleared = fields(data);
            let detail = match cleared.messages_cleared {
                Some(count) => format!(" ({count} messages removed)"),
                None => String::new(),
            };
            (
                Warning,
                ContextLimit,
                format!("Copilot cleared the conversation context{detail}"),
            )
        }
        "session.managed_settings_enforced" => (
            Warning,
            Policy,
            fields::<native::SessionManagedSettingsEnforcedData>(data).message,
        ),
        "session.sensitivity_label_observation" => {
            let sensitivity: Sensitivity = fields(data);
            let message = match sensitivity.outcome {
                Some("inherited") => "Copilot inherited a sensitivity label",
                Some("indeterminate") => "Copilot could not determine the sensitivity label",
                _ => return None,
            };
            (Warning, Policy, message.into())
        }
        "session.sandbox_state_changed" => (Warning, Policy, sandbox_state(event)?),
        "session.auto_tier_switch_failed" => (
            Warning,
            Runtime,
            "Copilot could not switch service tiers".into(),
        ),
        "session.escalated" => (
            Warning,
            Runtime,
            "Copilot escalated the model or workflow".into(),
        ),
        "session.model_deselected" => {
            let model = fields::<native::SessionModelDeselectedData>(data).previous_model;
            let detail = if model.is_empty() {
                String::new()
            } else {
                format!(" ({model})")
            };
            (
                Warning,
                Runtime,
                format!("Copilot cleared the model selection{detail}"),
            )
        }
        name @ ("user_input.requested"
        | "elicitation.requested"
        | "exit_plan_mode.requested"
        | "sampling.requested"
        | "auto_mode_switch.requested"
        | "auto_mode_recovery_consent.requested"
        | "session_limits_exhausted.requested") => (
            Error,
            Rejected,
            format!("Forge does not support the Copilot interaction `{name}`"),
        ),
        _ => return None,
    };
    activity(thread_id, severity, category, message)
}

/// Report MCP failures and requests for host credentials on the binding.
pub(super) fn mcp(event: &SessionEvent, thread_id: &ThreadId) -> Option<AdapterActivity> {
    use Category::{Authentication, Runtime};
    use native::McpServerStatus::{Failed, NeedsAuth};
    let server: McpServer<'_> = fields(&event.data);
    let name = server.server_name?;
    let (category, message) = match event.event_type.as_str() {
        "mcp.oauth_required" => (Authentication, format!("MCP server {name} requires OAuth")),
        "mcp.headers_refresh_required" => (
            Authentication,
            format!("MCP server {name} needs refreshed credentials"),
        ),
        "session.mcp_server_needs_reconnect" => {
            (Runtime, format!("MCP server {name} needs to reconnect"))
        }
        "session.mcp_server_status_changed" => match server.status {
            Some(Failed) => {
                let detail = server
                    .error
                    .and_then(SanitizedMessage::mcp_detail)
                    .map(|detail| format!("\n{}", detail.as_str()))
                    .unwrap_or_default();
                (
                    Runtime,
                    format!("MCP server {name} failed to connect{detail}"),
                )
            }
            Some(NeedsAuth) => (
                Authentication,
                format!("MCP server {name} needs authentication"),
            ),
            _ => return None,
        },
        _ => return None,
    };
    activity(thread_id, Severity::Warning, category, message)
}

fn model_failure(event: &SessionEvent) -> String {
    let failure: ModelFailure<'_> = fields(&event.data);
    // The SDK marks the raw provider error message as restricted telemetry.
    let model = failure
        .model
        .map(|model| format!(" ({model})"))
        .unwrap_or_default();
    let status = failure
        .status_code
        .map(|status| format!(" with HTTP {status}"))
        .unwrap_or_default();
    format!("Copilot model request{model} failed{status}")
}

fn truncation(event: &SessionEvent) -> String {
    let counts: Truncation = fields(&event.data);
    let removed = [
        counts
            .messages_removed_during_truncation
            .map(|count| format!("{count} messages")),
        counts
            .tokens_removed_during_truncation
            .map(|count| format!("{count} tokens")),
    ];
    let detail = removed
        .into_iter()
        .flatten()
        .collect::<Vec<_>>()
        .join(" and ");
    if detail.is_empty() {
        return "Copilot truncated the conversation context".into();
    }
    format!("Copilot truncated the conversation context ({detail} removed)")
}

fn sandbox_state(event: &SessionEvent) -> Option<String> {
    let state: SandboxState = fields(&event.data);
    (state.disabled_for_session == Some(true) || state.config.enabled == Some(false))
        .then(|| "Copilot's sandbox is disabled for this session".into())
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct ModelFailure<'a> {
    model: Option<&'a str>,
    status_code: Option<u16>,
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct Truncation {
    messages_removed_during_truncation: Option<u64>,
    tokens_removed_during_truncation: Option<u64>,
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct ContextCleared {
    messages_cleared: Option<u64>,
}

#[derive(Default, serde::Deserialize)]
struct Sensitivity<'a> {
    outcome: Option<&'a str>,
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct SandboxState {
    disabled_for_session: Option<bool>,
    config: SandboxConfig,
}

#[derive(Default, serde::Deserialize)]
struct SandboxConfig {
    enabled: Option<bool>,
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
struct McpServer<'a> {
    server_name: Option<&'a str>,
    status: Option<native::McpServerStatus>,
    error: Option<&'a str>,
}
