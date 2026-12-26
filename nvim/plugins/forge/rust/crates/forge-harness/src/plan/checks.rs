use crate::error::Result;
use forge_checks::{CheckPreview, preview::preview};

/// Preview the plan's checks without starting them.
pub(super) fn preview_plan(design: &super::DeclarationDesign) -> Result<Vec<CheckPreview>> {
    let Some(snapshot) = &design.check_configuration else {
        return Ok(Vec::new());
    };
    preview(&snapshot.definitions, &design.document.check_invocations)
        .map_err(crate::HarnessError::from)
}
