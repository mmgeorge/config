use super::CheckPreview;
use crate::error::Result;
use forge_checks::preview::{self, PlannedTests};
use std::path::Path;

/// Preview configured checks for planned changes without binding execution arguments.
pub(crate) async fn plan(
    workspace: &Path,
    design: &crate::plan::DeclarationDesign,
) -> Result<Vec<CheckPreview>> {
    let Some(snapshot) = &design.check_configuration else {
        return Ok(Vec::new());
    };
    if let Some(definitions) = &snapshot.explicit {
        return preview::explicit(definitions, &design.document.check_invocations)
            .map_err(crate::HarnessError::from);
    }
    let files = design.changed_paths();
    let mut config = snapshot.config.clone();
    for check in &mut config.definitions {
        if design.document.disabled_checks.contains(&check.id) {
            check.enabled = false;
        }
    }
    let planned = PlannedTests {
        whole_suites: design
            .document
            .test_scopes
            .iter()
            .filter_map(|(id, scope)| {
                (*scope == crate::plan::PlanTestScope::WholeSuite).then_some(id.as_str())
            })
            .collect(),
        present: design
            .document
            .tests
            .iter()
            .flat_map(|file| &file.cases)
            .any(|case| case.change != crate::plan::PlanTestChange::Removed),
        has_files: !design.document.tests.is_empty(),
    };
    preview::planned(
        workspace,
        &config,
        &files,
        design.document.checks.clone(),
        &planned,
    )
    .map_err(crate::HarnessError::from)
}
