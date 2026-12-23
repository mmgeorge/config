#![recursion_limit = "256"]

mod connection;
mod error;
mod executor;
mod protocol_version;
mod router;
pub mod rpc;
mod services;

pub use connection::serve;
pub use error::{Context, HostError, Result};
pub use executor::run as run_executor;
pub use protocol_version::WIRE_VERSION;
pub use rpc::git::{WriteAction, WriteRequest, WriteResponse};
