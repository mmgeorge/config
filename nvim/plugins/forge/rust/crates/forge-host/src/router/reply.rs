//! Wire shapes owned by host routes that combine results from several services.

use {
  crate::rpc::git::WriteReceipt,
  forge_buffer::identity::DocumentRevision,
  forge_status::{StatusActionAccepted, StatusDelta},
  serde::Serialize,
};

/// Encode a route's typed result once, before the server attaches the request ID.
pub(super) fn encode(value: impl Serialize) -> crate::Result<Payload> {
  Ok(serde_json::value::to_raw_value(&value)?)
}

pub(crate) type Payload = Box<serde_json::value::RawValue>;

#[derive(Serialize)]
pub(super) struct Closed {
  pub(crate) closed: bool,
}

#[derive(Serialize)]
pub(super) struct Collected {
  pub(crate) collected: bool,
}

#[derive(Serialize)]
pub(super) struct Acknowledged {
  pub(crate) acknowledged: bool,
}

#[derive(Serialize)]
pub(super) struct Saved {
  pub(crate) saved: bool,
}

#[derive(Serialize)]
pub(super) struct ReviewHeader<T> {
  pub(crate) comparison_changed: bool,
  pub(crate) timing: T,
}

/// Durations logged for one section read. Its rows arrive with the next render.
#[derive(Serialize)]
pub(super) struct ReviewSection {
  pub(crate) timing: forge_github_view::review::section::ReviewSectionTiming,
}

#[derive(Serialize)]
pub(super) struct ReviewLoad<T> {
  pub(crate) diagnostic: Vec<String>,
  pub(crate) timing: T,
}

#[derive(Serialize)]
pub(super) struct OpenProgress<T> {
  pub(crate) phase: &'static str,
  pub(crate) native: T,
  pub(crate) router_serialization_ms: u128,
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
  pub(crate) accepted: Acceptance,
  // Sample after serializing the operation itself, including any inline patch.
  #[serde(serialize_with = "elapsed", rename = "router_serialization_us")]
  pub(crate) started: std::time::Instant,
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
  pub(crate) receipt: WriteReceipt<'a>,
  #[serde(flatten)]
  pub(crate) refresh: Option<Refresh>,
}

#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum Refresh {
  Patch { patch: Option<Box<StatusDelta>> },
  Failure { refresh_error: String },
}

#[derive(Serialize)]
pub(super) struct StatusPatch {
  pub(crate) success: bool,
  pub(crate) patch: Option<StatusDelta>,
}

#[derive(Serialize)]
pub(crate) struct Resync {
  #[serde(skip_serializing_if = "Vec::is_empty")]
  pub(crate) diagnostic: Vec<String>,
}

#[derive(Serialize)]
pub(crate) struct Complete {
  pub(crate) part_count: usize,
  pub(crate) total_bytes: usize,
}

#[derive(Serialize)]
pub(crate) struct StatusSendTiming {
  pub(crate) operation_id: u64,
  pub(crate) phase: &'static str,
  pub(crate) revision: DocumentRevision,
  pub(crate) message_bytes: usize,
  pub(crate) file_count: usize,
  pub(crate) removed_count: usize,
  pub(crate) moved_count: usize,
  pub(crate) splice_count: usize,
  pub(crate) subscription_wait_us: u128,
  pub(crate) value_us: u128,
  pub(crate) size_probe_us: u128,
  pub(crate) transfer_wait_us: u128,
  pub(crate) transfer_encode_us: u128,
  pub(crate) framing: forge_protocol::outbound::SendTiming,
  pub(crate) enqueue_total_us: u128,
}
