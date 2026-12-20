use crate::error::Result;
pub(crate) use forge_harness_storage::preferences::*;
use std::path::Path;

/// Commit a recovered preference and its replay receipt in one persistent transaction.
pub(super) fn apply_configuration(
    root: &Path,
    intent: &super::configuration::ConfigurationIntent,
    preference: &crate::session::HarnessPreference,
) -> Result<()> {
    forge_harness_storage::preferences::apply_configuration(
        root,
        &intent.id,
        &intent.workspace,
        &intent.provider,
        preference,
    )
    .map_err(crate::HarnessError::from)
}
