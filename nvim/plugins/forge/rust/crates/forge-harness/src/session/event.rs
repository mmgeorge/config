//! Encode editor event payloads at the session boundary.

/// Encode the data sent with each editor event.
#[derive(serde::Serialize)]
#[serde(untagged)]
pub(super) enum EventDetails<'a> {
    Session {
        snapshot: &'a super::LiveSessionSnapshot,
    },
    Configuration {
        snapshot: &'a crate::session::LiveSessionSnapshot,
        operation_id: &'a str,
    },
    Command {
        id: &'a str,
        revision: u64,
    },
    Input {
        operation_id: &'a str,
        id: &'a str,
        sequence: u64,
    },
    Activity {
        runtime_epoch: &'a str,
        activity: &'a super::ActivitySnapshot,
    },
}

/// Distinguish advisory notices from errors requiring attention.
#[derive(serde::Serialize)]
#[serde(tag = "severity", rename_all = "snake_case")]
pub(super) enum Severity {
    Warning,
    Error,
}

/// Encode a provider diagnostic for the editor.
#[derive(serde::Serialize)]
#[serde(tag = "kind", rename = "error")]
pub(super) struct ProviderDiagnostic<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) code: Option<&'a str>,
    pub(super) text: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) data: Option<Severity>,
}

/// Report a host failure through the editor's provider error event.
pub(crate) fn provider_error(
    session_id: &str,
    text: &str,
    code: Option<&str>,
) -> forge_protocol::message::SessionEvent {
    forge_protocol::message::SessionEvent::new(
        session_id.to_owned(),
        forge_protocol::contract::SessionEventName::ProviderEvent,
        ProviderDiagnostic { code, text, data: None },
    )
    .expect("provider diagnostics contain only strings")
}
