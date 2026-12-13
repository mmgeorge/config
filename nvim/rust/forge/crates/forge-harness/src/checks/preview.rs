use super::CheckPreview;
use anyhow::Result;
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
        return preview::explicit(definitions, &design.document.check_invocations);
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
            .any(|case| case.change != crate::plan::DesignTestChange::Removed),
        has_files: !design.document.tests.is_empty(),
    };
    preview::planned(
        workspace,
        &config,
        &files,
        design.document.checks.clone(),
        &planned,
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// Supply a plan with a manual test check to keep trigger selection out of ownership preview.
    fn design() -> crate::plan::DeclarationDesign {
        serde_json::from_value(json!({
            "baseline":{}, "moved":{},
            "check_configuration":{"digest":"preview", "helper_digest":{}, "config":{
                "build":{"trigger":{"auto":false},"action":{"category":"custom","command":["unused"]}},
                "unit":{"trigger":{"auto":false},"action":{"category":"test","after":["build"],"adapter":{"script":{"command":["unused"]}}}}
            }}
        })).unwrap()
    }

    /// Separate empty and removal-only inventories from execution without launching discovery.
    #[tokio::test]
    async fn plan_preview_distinguishes_removal_verification_from_test_execution() {
        let workspace = tempfile::tempdir().unwrap();
        let mut design = design();
        let preview = plan(workspace.path(), &design).await.unwrap();
        let unit = preview.iter().find(|item| item.id == "unit").unwrap();
        assert!(!unit.selected && !unit.pending);
        assert_eq!(unit.reason, "No test execution requested by this plan");
        design.document.tests = serde_json::from_value(json!([{
            "file":"tests.lua", "cases":[{"name":"old", "change":"removed", "description":"retired"}]
        }])).unwrap();
        let preview = plan(workspace.path(), &design).await.unwrap();
        let unit = preview.iter().find(|item| item.id == "unit").unwrap();
        assert!(!unit.selected && !unit.pending);
        assert!(unit.reason.contains("verified absent"));
        design.document.tests[0].cases[0].change = crate::plan::DesignTestChange::Reused;
        let preview = plan(workspace.path(), &design).await.unwrap();
        let unit = preview.iter().find(|item| item.id == "unit").unwrap();
        assert!(unit.selected && unit.pending);
        assert!(
            preview
                .iter()
                .find(|item| item.id == "build")
                .unwrap()
                .selected
        );
    }

    /// Include manual whole-suite choices and their prerequisites even without planned tests.
    #[tokio::test]
    async fn whole_suite_preview_selects_dependencies_and_honors_disabled_checks() {
        let workspace = tempfile::tempdir().unwrap();
        let mut design = design();
        design
            .document
            .test_scopes
            .insert("unit".into(), crate::plan::PlanTestScope::WholeSuite);
        let preview = plan(workspace.path(), &design).await.unwrap();
        let unit = preview.iter().find(|item| item.id == "unit").unwrap();
        assert!(unit.selected && !unit.pending);
        assert!(
            preview
                .iter()
                .find(|item| item.id == "build")
                .unwrap()
                .selected
        );
        design.document.disabled_checks.push("unit".into());
        let preview = plan(workspace.path(), &design).await.unwrap();
        assert!(preview.iter().all(|item| !item.selected));
        assert_eq!(
            preview
                .iter()
                .find(|item| item.id == "unit")
                .unwrap()
                .reason,
            "Disabled for this plan"
        );
    }
}
