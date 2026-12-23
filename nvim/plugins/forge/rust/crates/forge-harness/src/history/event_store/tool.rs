//! Supply display measurements and the live writer to retained tool operations.
#[cfg(test)]
pub(super) use forge_history::tool::ToolOwner;
pub(super) use forge_history::tool::entity;
#[cfg(test)]
use forge_history::tool::{ToolFinish, ToolOpening};
pub(super) mod changes;
#[cfg(test)]
pub(in crate::history) mod runtime;
pub(super) mod timeout;

pub(in crate::history) const DISPLAY: forge_history::tool::ToolDisplay =
    forge_history::tool::ToolDisplay {
        outcome: crate::session::presentation::tool_outcome::native_outcome_line,
        changes: |changes| changes::capture(changes).map_err(Into::into),
    };
