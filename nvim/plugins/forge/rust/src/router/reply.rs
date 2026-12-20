//! Wire shapes owned by host routes that combine results from several services.

use crate::runtime::repository_write::WriteReceipt;
use forge_buffer::identity::DocumentRevision;
use forge_git_status::{StatusActionAccepted, StatusDelta};
use serde::Serialize;

#[derive(Serialize)]
pub(super) struct Closed {
    pub closed: bool,
}

#[derive(Serialize)]
pub(super) struct Collected {
    pub collected: bool,
}

#[derive(Serialize)]
pub(super) struct AnnotationSource {
    pub source_row: usize,
}

#[derive(Serialize)]
pub(super) struct Acknowledged {
    pub acknowledged: bool,
}

#[derive(Serialize)]
pub(super) struct Saved {
    pub saved: bool,
}

#[derive(Serialize)]
pub(super) struct ReviewHeader<T> {
    pub ready: bool,
    pub comparison_changed: bool,
    pub timing: T,
}

#[derive(Serialize)]
pub(super) struct ReviewLoad<T> {
    pub diagnostic: Vec<String>,
    pub timing: T,
}

#[derive(Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(super) enum ProviderEvent {
    Error { text: String },
}

#[derive(Serialize)]
pub(super) struct OpenProgress<T> {
    pub phase: &'static str,
    pub native: T,
    pub router_serialization_ms: u128,
}

#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum Acceptance {
    Published {
        operation_id: u64,
        accepted_revision: DocumentRevision,
        native_us: u128,
    },
    Inline(StatusActionAccepted),
}

#[derive(Serialize)]
pub(super) struct TimedAcceptance {
    #[serde(flatten)]
    pub accepted: Acceptance,
    // Sample after serializing the operation itself, including any inline patch.
    #[serde(serialize_with = "elapsed", rename = "router_serialization_us")]
    pub started: std::time::Instant,
}

fn elapsed<S: serde::Serializer>(
    started: &std::time::Instant,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    serializer.serialize_u128(started.elapsed().as_micros())
}

#[derive(Serialize)]
pub(super) struct StatusWrite<'a> {
    #[serde(flatten)]
    pub receipt: WriteReceipt<'a>,
    #[serde(flatten)]
    pub refresh: Option<Refresh>,
}

#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum Refresh {
    Patch { patch: Option<Box<StatusDelta>> },
    Failure { refresh_error: String },
}

#[derive(Serialize)]
pub(super) struct Projection {
    pub success: bool,
    pub patch: Option<StatusDelta>,
}

#[derive(Serialize)]
pub(super) struct Resync {
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub diagnostic: Vec<String>,
}

#[derive(Serialize)]
pub(super) struct Complete {
    pub part_count: usize,
    pub total_bytes: usize,
}

#[derive(Serialize)]
pub(super) struct DeliveryTiming {
    pub operation_id: u64,
    pub phase: &'static str,
    pub revision: DocumentRevision,
    pub message_bytes: usize,
    pub file_count: usize,
    pub removed_count: usize,
    pub moved_count: usize,
    pub splice_count: usize,
    pub subscription_wait_us: u128,
    pub value_us: u128,
    pub size_probe_us: u128,
    pub transfer_wait_us: u128,
    pub transfer_encode_us: u128,
    pub framing: forge_protocol::outbound::SendTiming,
    pub enqueue_total_us: u128,
}
