#![recursion_limit = "256"]

mod error;
mod host;
mod protocol_version;
mod router;
pub mod rpc;
mod runtime;
mod shutdown;

pub use error::{Context, HostError, Result};
pub use protocol_version::WIRE_VERSION;
pub use rpc::git::{WriteAction, WriteRequest, WriteResponse};
pub use shutdown::run as run_executor;
pub use host::serve;
