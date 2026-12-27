//! Shared wire records and bounded transport primitives for the Forge host.
//!
//! Outbound frame limits govern individual deliveries, not complete request
//! content. Bounded reads retain each complete JSONL request before decoding.

pub mod checks;
pub mod codec;
pub mod contract;
pub mod credit;
pub mod message;
pub use forge_rpc_policy as method_policy;
pub mod outbound;
pub mod timeout;
pub mod transfer;
mod typed;
pub use serde_json::Error as DecodeError;
pub use typed::{
  CommandResult, CommandTask, Commands, DeliveryError, Handler, Message, RequestContext, Responder,
};

/// Select a method for a typed request. Some methods multiplex actions that
/// return distinct reply types, selected by the action's caller.
pub trait HostRequest: serde::Serialize {
  fn method(&self) -> &'static str;
}

impl<T: RpcRequest> HostRequest for T {
  fn method(&self) -> &'static str {
    T::METHOD
  }
}

/// Bind one editor operation to its parameters and successful response.
/// The transport keeps the request ID available even when decoding parameters
/// fails.
pub trait RpcRequest: serde::Serialize {
  const METHOD: &'static str;
  type Response: serde::de::DeserializeOwned;

  fn into_request(self, id: u64) -> serde_json::Result<message::Request>
  where
    Self: Sized,
  {
    message::Request::new(id, Self::METHOD, self)
  }
}

#[derive(Clone, Copy, Debug, Default, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
/// Identifies whether a response came from the user or an elapsed deadline.
pub enum ResolutionSource {
  #[default]
  /// Records an explicitly confirmed response.
  User,
  /// Records an automatically selected or rejected response.
  Timeout,
}

pub const MAX_FRAME_BYTES: usize = 16 * 1024 * 1024;
pub const MAX_PENDING_FRAMES: usize = 4096;
pub const RESERVED_CONTROL_RECORDS: usize = 32;
pub const MAX_SNAPSHOT_PART_BYTES: usize = 256 * 1024;
