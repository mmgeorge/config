//! Retained check runs, evidence, and validated planned test selections.

pub mod completion;
pub mod evidence;
pub mod facts;
pub mod model;
pub mod planned;
mod verification;

#[cfg(test)]
use forge_checks::CheckScope;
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
pub enum CheckOwnerFailure {
    Unavailable,
    StaleScope,
    ConflictingRequest,
    Worker(anyhow::Error),
}

impl std::fmt::Display for CheckOwnerFailure {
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
impl std::error::Error for CheckOwnerFailure {}

/// Get the current Unix timestamp in milliseconds for check events.
pub fn now_ms() -> i64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis() as i64
}
