//! Share one ordered diagnostic writer across leases for each canonical data root.

mod future;
mod level;
mod policy;
mod store;
mod subscriber;
mod writer;

#[cfg(test)]
mod tests;

pub use level::LogLevel;
pub use policy::inspection_record;
pub use store::{TraceStatus, TraceStore};
pub use subscriber::install;
pub use writer::{TraceAdmission, TraceError, TraceResult, TraceStorage};
