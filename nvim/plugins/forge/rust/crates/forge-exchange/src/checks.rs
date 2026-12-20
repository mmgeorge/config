//! Retained check runs, evidence, and validated planned test selections.

pub mod completion;
pub mod evidence;
pub mod facts;
pub mod model;
pub mod planned;
mod verification;

use forge_checks::{
    CheckCategory, CheckConfig, CheckDefinition, CheckOperation, CheckOverrides, CheckPurpose,
    CheckSelection, CheckState, ConfigSnapshot, LiveCheckOutput, explicit, invocation,
};
pub use model::{
    CheckEvent, CheckEventKind, CheckRun, CheckSetupState, CommandCheck, PreparedCheckRun,
    ResidentCheckRuns,
};
pub use planned::PlannedTestExecution;

/// Report normalized admission, ownership, or worker failures to the requesting tool.
#[derive(Debug)]
pub enum CheckOwnerFailure<E = crate::ExchangeError> {
    Unavailable,
    StaleScope,
    ConflictingRequest,
    Worker(E),
}

impl<E: std::fmt::Display> std::fmt::Display for CheckOwnerFailure<E> {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Unavailable => formatter.write_str("check owner is unavailable"),
            Self::StaleScope => formatter.write_str("check request no longer owns its invocation"),
            Self::ConflictingRequest => {
                formatter.write_str("tool-call identity was reused with different check input")
            }
            Self::Worker(error) => write!(formatter, "check operation failed: {error:#}"),
        }
    }
}
impl<E: std::error::Error + 'static> std::error::Error for CheckOwnerFailure<E> {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Worker(error) => Some(error),
            Self::Unavailable | Self::StaleScope | Self::ConflictingRequest => None,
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
