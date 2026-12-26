//! Retained check runs and command evidence.

pub mod heading;
pub mod model;
pub mod result;

use forge_checks::{
    CheckCategory, CheckState, ConfigSnapshot, LiveCheckOutput, explicit, invocation,
};
pub use model::CheckEventKind;
pub use model::CheckRun;
pub use model::CommandCheck;
pub use model::LiveCheckRuns;

/// Report why a check request was rejected or failed.
#[derive(Debug)]
pub enum CheckRequestError<E = crate::ExchangeError> {
    Unavailable,
    StaleScope,
    Worker(E),
}

impl<E: std::fmt::Display> std::fmt::Display for CheckRequestError<E> {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Unavailable => formatter.write_str("the check service is unavailable"),
            Self::StaleScope => {
                formatter.write_str("check request no longer belongs to the active invocation")
            }
            Self::Worker(error) => write!(formatter, "check operation failed: {error:#}"),
        }
    }
}
impl<E: std::error::Error + 'static> std::error::Error for CheckRequestError<E> {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Worker(error) => Some(error),
            Self::Unavailable | Self::StaleScope => None,
        }
    }
}

/// Get the current Unix timestamp in milliseconds for check events.
pub fn now_ms() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis() as i64
}
