//! Encode editor notifications at the session event boundary.

/// Describe the editor-visible facts committed by the exchange owner.
#[derive(serde::Serialize)]
#[serde(untagged)]
pub(super) enum Notification<'a> {
    Session {
        snapshot: &'a crate::session::state::LiveSessionSnapshot,
    },
    Configuration {
        snapshot: &'a crate::session::state::LiveSessionSnapshot,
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

/// Encode a provider diagnostic, omitting fields absent from the originating notification.
#[derive(serde::Serialize)]
#[serde(tag = "kind", rename = "error")]
pub(super) struct ProviderDiagnostic<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) code: Option<&'a str>,
    pub(super) text: &'a str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) data: Option<Severity>,
}
