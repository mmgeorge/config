#![recursion_limit = "256"]

pub mod diagram;
mod error;
pub mod handshake;
mod host;
pub mod markdown;
mod protocol_version;
mod router;
mod server;
mod status;

pub use {
  error::{Context, HostError, Result},
  protocol_version::WIRE_VERSION,
  server::Server,
  host::SHUTDOWN_DEADLINE,
};
