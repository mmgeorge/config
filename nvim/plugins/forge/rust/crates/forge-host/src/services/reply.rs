//! Wire shapes owned by host routes that combine results from several services.

use {
  crate::rpc::git::WriteReceipt,
  forge_buffer::identity::DocumentRevision,
  forge_status::{StatusActionAccepted, StatusDelta},
  serde::Serialize,
};

#[derive(Serialize)]
pub(super) struct Closed {
  pub(crate) closed: bool,
}

#[derive(Serialize)]
pub(super) struct Collected {
  pub(crate) collected: bool,
}

#[derive(Serialize)]
pub(super) struct Saved {
  pub(crate) saved: bool,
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
pub(super) struct StatusWrite {
  #[serde(flatten)]
  pub(crate) receipt: WriteReceipt,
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
