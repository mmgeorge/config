//! Share one ordered diagnostic writer across leases for each canonical data root.

mod inspection;
mod level;
mod policy;
mod store;
mod subscriber;
mod writer;

pub use inspection::InspectionRecord;
pub use level::LogLevel;
pub use store::TraceStore;
pub use subscriber::install;
pub use writer::{TraceError, TraceResult, TraceStorage};
