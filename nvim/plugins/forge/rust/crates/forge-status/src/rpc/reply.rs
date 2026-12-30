use {
  crate::{StatusActionAccepted, StatusDelta, service::StatusOpenTiming},
  forge_buffer::identity::DocumentRevision,
  forge_git::rpc::write::WriteReceipt,
  serde::Serialize,
};

/// Carry a resynchronization diagnostic when recovery has more detail.
#[derive(Serialize)]
pub struct Resync {
  /// Diagnostics associated with the requested resynchronization.
  #[serde(skip_serializing_if = "Vec::is_empty")]
  pub diagnostic: Vec<String>,
}

#[derive(Serialize)]
/// Report whether closing a Status document found an admitted document.
pub(crate) struct Closed {
  pub(super) closed: bool,
}

#[derive(Serialize)]
/// Describe native and serialization timing for an initial snapshot.
pub(super) struct OpenProgress {
  pub(super) phase: &'static str,
  pub(super) native: StatusOpenTiming,
  pub(super) router_serialization_ms: u128,
}

#[derive(Serialize)]
#[serde(untagged)]
/// Identify an update already published or carry it inline.
pub(super) enum Acceptance {
  Published {
    operation_id: u64,
    accepted_revision: DocumentRevision,
    native_us: u128,
  },
  Inline(StatusActionAccepted),
}

#[derive(Serialize)]
/// Carry write acceptance and elapsed serialization time.
pub(crate) struct TimedAcceptance {
  #[serde(flatten)]
  pub(super) accepted: Acceptance,
  // Sample after serializing the operation itself, including any inline patch.
  #[serde(serialize_with = "elapsed", rename = "router_serialization_us")]
  pub(super) started: std::time::Instant,
}

fn elapsed<S: serde::Serializer>(
  started: &std::time::Instant,
  serializer: S,
) -> Result<S::Ok, S::Error> {
  serializer.serialize_u128(started.elapsed().as_micros())
}

#[derive(Serialize)]
/// Combine a write receipt with any refresh information.
pub(crate) struct StatusWrite {
  #[serde(flatten)]
  pub(super) receipt: WriteReceipt,
  #[serde(flatten)]
  pub(super) refresh: Option<Refresh>,
}

#[derive(Serialize)]
#[serde(untagged)]
/// Report the patch or diagnostic after a committed write.
pub(super) enum Refresh {
  Patch { patch: Option<Box<StatusDelta>> },
  Failure { refresh_error: String },
}

#[derive(Serialize)]
/// Report a successful input and its optional patch.
pub(crate) struct StatusPatch {
  pub(super) success: bool,
  pub(super) patch: Option<StatusDelta>,
}
