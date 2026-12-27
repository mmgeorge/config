//! Share one ordered diagnostic writer across leases for each canonical data
//! root.

mod inspection;
mod level;
mod policy;
mod store;
mod subscriber;
mod writer;

pub use {
  inspection::InspectionRecord,
  level::LogLevel,
  store::TraceStore,
  subscriber::install,
  writer::{TraceError, TraceResult, TraceStorage},
};
