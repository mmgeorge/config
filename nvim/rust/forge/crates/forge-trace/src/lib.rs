//! Share one ordered diagnostic writer across leases for each canonical data root.

mod future;
mod inspection;
mod level;
mod policy;
mod store;
mod subscriber;
mod writer;

pub use inspection::{InspectionRecord, TraceChunk};
pub use level::LogLevel;
pub use store::{TraceStatus, TraceStore};
pub use subscriber::install;
pub use writer::{TraceAdmission, TraceError, TraceResult, TraceStorage};
