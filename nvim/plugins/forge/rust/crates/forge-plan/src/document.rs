use super::DeclarationDesign;
use crate::error::{Context, Result};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::path::Path;

pub const PROVISIONAL_PLAN_TITLE: &str = "Planning in progress";
pub const PLAN_SCHEMA_VERSION: u32 = 24;

/// Owns the complete canonical plan consumed by review and execution.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanDocument {
    pub schema_version: u32,
    pub version: u64,
    pub plan_id: String,
    pub title: String,
    pub prompt: String,
    pub design: DeclarationDesign,
}

impl PlanDocument {
    /// Import a fresh observation of the authored files without changing the reviewed document.
    /// Preserve the document version when only line endings changed.
    pub fn import_draft(
        &self,
        fingerprint: String,
        artifacts: BTreeMap<String, String>,
        proposals: BTreeMap<String, String>,
        baseline: BTreeMap<String, super::DeclarationFile>,
    ) -> Result<Self> {
        let previous = &self.design;
        let version = if previous.authoring_fingerprint.as_ref() == Some(&fingerprint) {
            self.version
        } else {
            self.version.checked_add(1).context("plan version exhausted")?
        };
        let mut design = DeclarationDesign {
            authoring_fingerprint: Some(fingerprint),
            check_preview: previous.check_preview.clone(),
            check_preview_source: previous.check_preview_source.clone(),
            check_configuration: previous.check_configuration.clone(),
            document: previous.document.clone(),
            artifact_text: artifacts,
            line_width: previous.line_width,
            baseline,
            proposed_source: proposals,
            parsed: None,
        };
        if !design.artifact_text.contains_key(super::PlanArtifact::Walkthrough.path()) {
            design.document.walkthrough.clear();
        }
        let overview = design.artifact_text.get(super::PlanArtifact::Overview.path())
            .context("required planning artifact is missing")?;
        let title = super::design_artifact::overview_title(overview).unwrap_or(&self.title).to_owned();
        Ok(Self {
            schema_version: self.schema_version,
            version,
            plan_id: self.plan_id.clone(),
            title,
            prompt: self.prompt.clone(),
            design,
        })
    }

    /// Require that a validated submission still belongs to the observed draft.
    pub fn require_draft(&self, expected: &Self) -> Result<()> {
        crate::error::ensure!(
            self.plan_id == expected.plan_id
                && (self.version == expected.version || expected.version.checked_add(1) == Some(self.version)),
            "validated document identity changed before submission"
        );
        Ok(())
    }

    /// Recheck the authored declarations and validation evidence of an execution amendment.
    pub fn validate_amendment(&self, workspace: &Path) -> Result<()> {
        let design = &self.design;
        design.validate()?;
        super::declaration::DeclarationValidationError::ensure_empty(
            design.authored_diagnostics(workspace)?,
        )?;
        design.parsed()?.validation.as_ref()
            .context("execution revision has no validation evidence")?
            .ensure_valid()?;
        self.validate_for_submission()
    }

    /// Report whether a reviewed document plans the same work as the submitted revision.
    ///
    /// A check toggle rewrites how the selection is spelled, such as an explicit list in place
    /// of the default, and regenerates `docs/checks.md` and the authoring fingerprint that binds
    /// it, so the documents compare by their effective selection instead. The fingerprint is a
    /// digest of the authored text and baselines the comparison already reads, and text compares
    /// with LF line endings, because a provider on Windows writes CRLF files that Harness's own
    /// rewrite of the planning directory turns into LF.
    pub fn plans_same_work(&self, reviewed: &Self) -> Result<bool> {
        if self == reviewed {
            return Ok(true);
        }
        let left = &self.design;
        let right = &reviewed.design;
        let authored = |(path, _): &(&String, &String)| path.as_str() != super::PlanArtifact::Checks.path();
        Ok(self.schema_version == reviewed.schema_version
            && self.plan_id == reviewed.plan_id
            && self.title == reviewed.title
            && self.prompt == reviewed.prompt
            && left.check_configuration == right.check_configuration
            && left.line_width == right.line_width
            && left.baseline == right.baseline
            && left.parsed == right.parsed
            && left.document.overview == right.document.overview
            && left.document.flows == right.document.flows
            && left.document.tests == right.document.tests
            && left.document.check_invocations == right.document.check_invocations
            && left.document.walkthrough == right.document.walkthrough
            && same_text(left.artifact_text.iter().filter(authored), right.artifact_text.iter().filter(authored))
            && same_text(left.proposed_source.iter(), right.proposed_source.iter()))
    }

    /// Validate the plan's identity and design, allowing an incomplete draft.
    pub fn validate(&self) -> Result<()> {
        crate::error::ensure!(
            self.schema_version == PLAN_SCHEMA_VERSION,
            "unsupported plan format version {}",
            self.schema_version
        );
        crate::error::ensure!(
            self.version > 0 && !self.plan_id.is_empty() && !self.title.trim().is_empty(),
            "design identity, title, and version are required"
        );
        self.design.validate()
    }

    /// Validate that one working document can enter mandatory review.
    pub fn validate_for_submission(&self) -> Result<()> {
        self.validate()?;
        self.design.parsed()?;
        let overview = super::design_artifact_text(super::PlanArtifact::Overview, &self.design)?;
        crate::error::ensure!(
            !overview.trim().is_empty(),
            "plan:overview.md must contain non-whitespace text"
        );
        Ok(())
    }

    /// Include effective reviewer choices alongside the submitted artifacts.
    pub fn execution_json(&self) -> Result<String> {
        #[derive(Serialize)]
        struct AcceptedChecks<'a> {
            enabled: &'a [String],
            invocations: &'a [forge_checks::explicit::Invocation],
            planned_cases: &'a [crate::PlanTestFile],
            manual_actions: Vec<String>,
        }
        #[derive(Serialize)]
        struct ModelPlan<'a> {
            plan_id: &'a str,
            version: u64,
            title: &'a str,
            request: &'a str,
            declaration_files: crate::design::DesignFiles<'a>,
            artifacts: std::collections::BTreeMap<&'static str, String>,
            accepted_checks: AcceptedChecks<'a>,
        }
        let design = &self.design;
        Ok(super::codec::to_string_pretty(&ModelPlan {
            plan_id: &self.plan_id,
            version: self.version,
            title: &self.title,
            request: &self.prompt,
            declaration_files: design.files(),
            artifacts: super::design_artifact::model_artifacts(design)?,
            accepted_checks: AcceptedChecks {
                enabled: &design.document.checks,
                invocations: &design.document.check_invocations,
                planned_cases: &design.document.tests,
                manual_actions: design.document.manual_checks(),
            },
        })?)
    }
}

fn same_text<'a>(
    mut left: impl Iterator<Item = (&'a String, &'a String)>,
    mut right: impl Iterator<Item = (&'a String, &'a String)>,
) -> bool {
    loop {
        match (left.next(), right.next()) {
            (None, None) => return true,
            (Some((path, text)), Some((other_path, other_text))) if path == other_path => {
                if text != other_text
                    && (!text.contains('\r') && !other_text.contains('\r')
                        || super::design_artifact::lf_line_endings(text)
                            != super::design_artifact::lf_line_endings(other_text))
                {
                    return false;
                }
            }
            _ => return false,
        }
    }
}

#[cfg(any(test, feature = "test-fixtures"))]
pub fn test_fixture(plan_id: &str, prompt: &str) -> PlanDocument {
    let mut design = DeclarationDesign::scratch(Default::default()).expect("empty plan fixture");
    design.document.overview = prompt.into();
    PlanDocument {
        schema_version: PLAN_SCHEMA_VERSION,
        version: 1,
        plan_id: plan_id.into(),
        title: "Structured plan".into(),
        prompt: prompt.into(),
        design,
    }
}
