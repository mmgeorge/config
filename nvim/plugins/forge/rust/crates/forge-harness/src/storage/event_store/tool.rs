//! Supply display measurements and the live writer to retained tool operations.
pub(super) use forge_harness_storage::tool::{ToolFinish, ToolOpening, ToolOwner, entity};
pub(super) mod changes;
pub(in crate::storage) mod runtime;
pub(super) mod timeout;

pub(in crate::storage) const DISPLAY: forge_harness_storage::tool::ToolDisplay =
    forge_harness_storage::tool::ToolDisplay {
        outcome: crate::buffer::tool_outcome::native_outcome_line,
        changes: |changes| changes::capture(changes).map_err(Into::into),
    };
