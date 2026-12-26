//! Decode optional observations that carry no execution authority.

use crate::transport::protocol::NativeMessage;
use forge_provider_api::{ProviderErrorKind, ProviderNoticeSeverity};
use serde::Deserialize;

pub(super) enum Notice {
    Display(ProviderNoticeSeverity, ProviderErrorKind, String),
    Rerouted {
        from_model: String,
        to_model: String,
    },
    Status(Option<&'static str>),
    ReviewFinished(ReviewFinished),
    Ignored,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct ReviewFinished {
    pub(crate) target_item_id: Option<String>,
    pub(crate) review: Review,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) struct Review {
    pub(crate) status: ReviewStatus,
    pub(crate) risk_level: Option<String>,
    pub(crate) rationale: Option<String>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
pub(super) enum ReviewStatus {
    Denied,
    TimedOut,
    #[serde(other)]
    Other,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct ModelReroute {
    from_model: String,
    to_model: String,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct SafetyBuffering {
    show_buffering_ui: bool,
}

#[derive(Deserialize, Default)]
struct DisplayFields {
    message: Option<String>,
    summary: Option<String>,
    details: Option<String>,
    name: Option<String>,
    status: Option<String>,
    success: Option<bool>,
}

/// Ignore routine notifications before either native or unsupported warnings are published.
pub(super) fn ignored(method: &str) -> bool {
    matches!(
        method,
        "account/rateLimits/updated"
            | "account/updated"
            | "fs/changed"
            | "item/plan/delta"
            | "process/exited"
            | "rawResponse/completed"
            | "remoteControl/status/changed"
            | "serverRequest/resolved"
            | "skills/changed"
            | "thread/archived"
            | "thread/closed"
            | "thread/deleted"
            | "thread/goal/cleared"
            | "thread/goal/updated"
            | "thread/name/updated"
            | "thread/prediction/updated"
            | "thread/readState/changed"
            | "thread/reverted"
            | "thread/settings/updated"
            | "thread/started"
            | "thread/status/changed"
            | "thread/unarchived"
            | "turn/diff/updated"
            | "turn/moderationMetadata"
            | "turn/plan/updated"
    ) || method.starts_with("hook/")
        || method.starts_with("thread/realtime/")
        || method.starts_with("fuzzyFileSearch/")
}

/// Decode the status or display fields for supported notices.
pub(super) fn decode(message: &NativeMessage) -> Option<Notice> {
    let notice = match message.method.as_str() {
        "item/autoApprovalReview/started" => Notice::Status(Some("Guardian reviewing command...")),
        "item/autoApprovalReview/completed" => ReviewFinished::deserialize(&message.params)
            .map_or(Notice::Status(None), Notice::ReviewFinished),
        "model/safetyBuffering/updated" => {
            let value = SafetyBuffering::deserialize(&message.params).ok()?;
            Notice::Status(
                value
                    .show_buffering_ui
                    .then_some("Waiting for model safety checks..."),
            )
        }
        "modelProvider/authRecoveryStarted" => Notice::Status(Some("Recovering authentication...")),
        "modelProvider/authRecoveryCompleted" => Notice::Status(None),
        "model/rerouted" => {
            let ModelReroute {
                from_model,
                to_model,
            } = ModelReroute::deserialize(&message.params).ok()?;
            Notice::Rerouted {
                from_model,
                to_model,
            }
        }
        method => {
            let (category, heading) = display_heading(method)?;
            let fields = DisplayFields::deserialize(&message.params).unwrap_or_default();
            display(method, category, heading, fields)
        }
    };
    Some(notice)
}

fn display_heading(method: &str) -> Option<(ProviderErrorKind, &'static str)> {
    use ProviderErrorKind::{Authentication, Initialization, Policy, Runtime, Transport, Unknown};
    Some(match method {
        "warning" => (Unknown, "Codex reported a warning."),
        "configWarning" => (Initialization, "Codex reported a configuration warning."),
        "deprecationNotice" => (Runtime, "Codex reported a deprecation."),
        "windows/worldWritableWarning" => (Policy, "Codex found world-writable paths."),
        "guardianWarning" => (Policy, "Codex Guardian reported a warning."),
        "autoApprovalReview/strictReviewRequired" => {
            (Policy, "Codex requires strict Guardian review.")
        }
        "mcpServer/startupStatus/updated" => (Initialization, "Codex MCP server failed to start"),
        "mcpServer/oauthLogin/completed" => (Authentication, "Codex MCP OAuth login failed"),
        "thread/environment/connected" => (Transport, "Codex environment connected."),
        "thread/environment/disconnected" => (Transport, "Codex environment disconnected."),
        "windowsSandbox/setupCompleted" => (Policy, "Codex Windows sandbox setup failed."),
        _ => return None,
    })
}

fn display(
    method: &str,
    category: ProviderErrorKind,
    heading: &str,
    fields: DisplayFields,
) -> Notice {
    use ProviderNoticeSeverity::{Info, Warning};
    match method {
        "mcpServer/startupStatus/updated" if fields.status.as_deref() != Some("failed") => {
            Notice::Ignored
        }
        "mcpServer/oauthLogin/completed" if fields.success != Some(false) => Notice::Ignored,
        "mcpServer/startupStatus/updated" | "mcpServer/oauthLogin/completed" => {
            let text = fields.name.map_or_else(
                || format!("{heading}."),
                |name| format!("{heading} ({name})."),
            );
            Notice::Display(Warning, category, text)
        }
        "windowsSandbox/setupCompleted" if fields.success == Some(true) => Notice::Display(
            Info,
            category,
            "Codex Windows sandbox setup completed.".to_owned(),
        ),
        "thread/environment/connected" => Notice::Display(Info, category, heading.to_owned()),
        _ => {
            let mut text = fields
                .message
                .or(fields.summary)
                .filter(|text| !text.trim().is_empty())
                .unwrap_or_else(|| heading.to_owned());
            if method == "warning"
                && is_resume_model_warning(&text)
                && fields
                    .details
                    .as_deref()
                    .is_none_or(|details| details.trim().is_empty())
            {
                return Notice::Ignored;
            }
            if let Some(details) = fields.details.filter(|text| !text.trim().is_empty()) {
                text.push('\n');
                text.push_str(&details);
            }
            Notice::Display(Warning, category, text)
        }
    }
}

fn is_resume_model_warning(text: &str) -> bool {
    let Some((recorded, rest)) = text
        .trim()
        .strip_prefix("This session was recorded with model `")
        .and_then(|s| s.split_once("` but is resuming with `"))
    else {
        return false;
    };
    let Some((_, suggestion)) = rest.split_once("`. Consider switching back to `") else {
        return false;
    };
    suggestion.strip_suffix("` as it may affect Codex performance.") == Some(recorded)
}

#[test]
fn only_resume_model_advice_is_ignored() {
    let warning = "This session was recorded with model `old` but is resuming with `new`. Consider switching back to `old` as it may affect Codex performance.";
    for (message, ignored) in [(warning, true), ("Model unavailable", false)] {
        let fields = DisplayFields {
            message: Some(message.to_owned()),
            ..Default::default()
        };
        let (category, heading) = display_heading("warning").unwrap();
        assert_eq!(
            matches!(
                display("warning", category, heading, fields),
                Notice::Ignored
            ),
            ignored
        );
    }
}
