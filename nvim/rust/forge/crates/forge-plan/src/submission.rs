//! Retain advisory discovery observations separately from execution evidence.

use crate::{DeclarationDesign, PlanTestChange};
use anyhow::{Result, ensure};
use forge_checks::DiscoveryInputs;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// Identify one warning within the exact submitted test artifact.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
pub struct PlannedTestWarning {
    pub file: String,
    pub name: String,
    pub change: PlanTestChange,
    pub line: usize,
    pub message: String,
}

/// Preserve a submission's observations and the inputs under which they were collected.
/// These observations never certify a test result or a removed test's absence.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(try_from = "RawSubmissionWarnings")]
pub struct SubmissionWarnings {
    document_version: u64,
    plan_inputs: String,
    source_snapshot: String,
    inputs: DiscoveryInputs,
    warnings: Vec<PlannedTestWarning>,
}

impl SubmissionWarnings {
    /// Get the submitted warning entries without permitting mutation of their identities.
    pub fn warnings(&self) -> &[PlannedTestWarning] {
        &self.warnings
    }

    /// Check the authored artifact and reviewer choices before attaching saved line locations.
    pub fn matches_plan(&self, design: &DeclarationDesign) -> Result<bool> {
        Ok(self.plan_inputs == fingerprint(design)?)
    }
}

/// Validate restored advisory records at their serialization boundary.
#[derive(Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
struct RawSubmissionWarnings {
    document_version: u64,
    plan_inputs: String,
    source_snapshot: String,
    inputs: DiscoveryInputs,
    warnings: Vec<PlannedTestWarning>,
}

impl TryFrom<RawSubmissionWarnings> for SubmissionWarnings {
    type Error = anyhow::Error;

    /// Reject records with missing revision, snapshot, or authored warning identity.
    fn try_from(raw: RawSubmissionWarnings) -> Result<Self> {
        let RawSubmissionWarnings {
            document_version,
            plan_inputs,
            source_snapshot,
            inputs,
            warnings,
        } = raw;
        ensure!(
            document_version > 0,
            "warning document version must be positive"
        );
        ensure!(!plan_inputs.is_empty(), "warning plan inputs are missing");
        ensure!(
            !source_snapshot.is_empty(),
            "warning source snapshot is missing"
        );
        let mut entries = std::collections::BTreeSet::new();
        for warning in &warnings {
            forge_checks::config::relative_path(&warning.file)?;
            ensure!(
                !warning.name.trim().is_empty()
                    && !warning.message.trim().is_empty()
                    && warning.line > 0,
                "warning authored identity or message is missing"
            );
            ensure!(
                warning.change != PlanTestChange::New,
                "new tests have no submission discovery warning"
            );
            ensure!(
                entries.insert((&warning.file, &warning.name)),
                "duplicate submitted test warning"
            );
        }
        Ok(Self {
            document_version,
            plan_inputs,
            source_snapshot,
            inputs,
            warnings,
        })
    }
}

/// Bind line locations to exact artifact text and the reviewer-owned selection inputs.
fn fingerprint(design: &DeclarationDesign) -> Result<String> {
    let tests = crate::design_artifact_text(crate::PlanArtifact::Tests, "", design)?;
    Ok(crate::digest(&serde_json::to_vec(&(
        tests,
        &design.document.tests,
        &design.document.checks,
        &design.document.disabled_checks,
        &design.document.test_scopes,
    ))?))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Bind a warning to an authored entry without running discovery or a subprocess.
    fn fixture() -> (DeclarationDesign, RawSubmissionWarnings) {
        let mut design = DeclarationDesign::default();
        design.document.tests = vec![crate::PlanTestFile {
            file: "tests.rs".into(),
            cases: vec![crate::test_selection::PlanTestCase {
                name: "missing".into(),
                target: None,
                change: PlanTestChange::Modified,
                description: "coverage".into(),
            }],
        }];
        design.artifact_text.insert(
            "plan:tests.md".into(),
            "## tests.rs\n- modified `missing`: coverage\n".into(),
        );
        let inputs = DiscoveryInputs {
            snapshot: forge_checks::ConfigSnapshot {
                digest: "configuration".into(),
                config: forge_checks::CheckConfig {
                    version: 2,
                    definitions: Vec::new(),
                },
                helper_digest: [(".forge/checks/tests.nu".into(), "helper".into())].into(),
                explicit: None,
            },
            task_id: Some("task".into()),
            overrides: forge_checks::CheckOverrides {
                enabled: [("tests".into(), true)].into(),
                ..Default::default()
            },
        };
        let report = RawSubmissionWarnings {
            plan_inputs: fingerprint(&design).unwrap(),
            document_version: 7,
            source_snapshot: "source-snapshot".into(),
            inputs,
            warnings: vec![PlannedTestWarning {
                file: "tests.rs".into(),
                name: "missing".into(),
                change: PlanTestChange::Modified,
                line: 2,
                message: "planned test missing in tests.rs: not found".into(),
            }],
        };
        (design, report)
    }

    #[test]
    fn rejects_invalid_and_duplicate_warning_identities() {
        let invalid: [fn(&mut PlannedTestWarning); 3] = [
            |warning| warning.line = 0,
            |warning| warning.name.clear(),
            |warning| warning.change = PlanTestChange::New,
        ];
        for edit in invalid {
            let (_, mut report) = fixture();
            edit(&mut report.warnings[0]);
            assert!(SubmissionWarnings::try_from(report).is_err());
        }
        let (_, mut report) = fixture();
        report.warnings.push(report.warnings[0].clone());
        assert!(SubmissionWarnings::try_from(report).is_err());
    }

    /// Do not reattach a saved line after an artifact or reviewer selection edit.
    #[test]
    fn artifact_and_selection_edits_make_saved_locations_stale() {
        let (design, report) = fixture();
        let report = SubmissionWarnings::try_from(report).unwrap();
        assert!(report.matches_plan(&design).unwrap());
        let mut edited = design.clone();
        edited
            .artifact_text
            .get_mut("plan:tests.md")
            .unwrap()
            .insert(0, '\n');
        assert!(!report.matches_plan(&edited).unwrap());
        let mut edited = design.clone();
        edited.document.tests[0].cases[0].name = "different".into();
        assert!(!report.matches_plan(&edited).unwrap());
        let mut edited = design.clone();
        edited.document.disabled_checks.push("tests".into());
        assert!(!report.matches_plan(&edited).unwrap());
        let mut edited = design;
        edited
            .document
            .test_scopes
            .insert("tests".into(), crate::PlanTestScope::WholeSuite);
        assert!(!report.matches_plan(&edited).unwrap());
    }
}
