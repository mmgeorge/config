use super::DeclarationDesign;
use crate::error::Result;
use serde::{Deserialize, Serialize};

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
    /// Report whether a reviewed document plans the same work as the submitted revision.
    ///
    /// A check toggle rewrites how the selection is spelled, such as an explicit list in place
    /// of the default, and regenerates `docs/checks.md` and the authoring fingerprint that binds
    /// it, so the documents compare by their effective selection instead. The fingerprint is a
    /// digest of the authored text and baselines the comparison already reads, and text compares
    /// with LF line endings, because a provider on Windows writes CRLF files that Harness's own
    /// rewrite of the planning directory turns into LF.
    pub fn plans_same_work(&self, reviewed: &Self) -> Result<bool> {
        let comparable = |document: &Self| {
            let mut plan = document.clone();
            plan.version = 0;
            let design = &mut plan.design;
            design.check_preview.clear();
            design.check_preview_source.clear();
            design.authoring_fingerprint = None;
            design
                .artifact_text
                .remove(super::PlanArtifact::Checks.path());
            for text in design
                .artifact_text
                .values_mut()
                .chain(design.proposed_source.values_mut())
            {
                *text = super::design_artifact::lf_line_endings(text);
            }
            design.document.checks.clear();
            plan
        };
        Ok(self == reviewed || comparable(self) == comparable(reviewed))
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
