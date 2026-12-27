//! Status events shared by snapshots and the subscription stream.

use {forge_buffer::identity::DocumentRevision, serde::Serialize};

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
