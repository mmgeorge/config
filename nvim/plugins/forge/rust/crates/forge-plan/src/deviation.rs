use super::document::PlanDocument;
use super::edit::{PlanEditRequest, PlanMutation, apply_plan_edit};
use crate::error::Result;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// Defines whether one divergence changes accepted scope.
#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanDeviationKind {
    Informational,
    Scope,
}

/// Defines the final review disposition of one deviation.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanDeviationDisposition {
    Recorded,
    Pending,
    AutoApproved,
    UserApproved,
    Rejected,
}

/// Represents one execution-time divergence from accepted intent.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct PlanDeviation {
    pub id: String,
    pub plan_id: String,
    pub execution_id: String,
    pub kind: PlanDeviationKind,
    pub disposition: PlanDeviationDisposition,
    pub summary: String,
    pub reason: String,
    pub task_path: Option<String>,
    pub subtask_path: Option<String>,
    #[serde(default)]
    pub affected_paths: Vec<String>,
    #[serde(default)]
    pub proposed_changes: PlanMutation,
    pub created_at_ms: i64,
    pub resolved_at_ms: Option<i64>,
}

/// Carries one model-authored divergence before Harness assigns lifecycle metadata.
#[derive(Clone, Debug, Deserialize, JsonSchema, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanDeviationRequest {
    pub plan_id: String,
    pub kind: PlanDeviationKind,
    pub summary: String,
    pub reason: String,
    pub task_path: Option<String>,
    pub subtask_path: Option<String>,
    #[serde(default)]
    pub affected_paths: Vec<String>,
    pub proposed_changes: PlanMutation,
}

impl PlanDeviation {
    /// Validate deviation evidence before persistence or review.
    pub fn validate(&self) -> Result<()> {
        crate::error::ensure!(
            !self.summary.trim().is_empty(),
            "deviation summary cannot be empty"
        );
        crate::error::ensure!(
            !self.reason.trim().is_empty(),
            "deviation reason cannot be empty"
        );
        match self.kind {
            PlanDeviationKind::Informational => crate::error::ensure!(
                self.proposed_changes.is_empty(),
                "informational deviation cannot change the plan"
            ),
            PlanDeviationKind::Scope => crate::error::ensure!(
                !self.proposed_changes.is_empty(),
                "scope deviation requires semantic changes"
            ),
        }
        Ok(())
    }
}

/// Represents accepted intent plus every approved scope overlay.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct EffectivePlan {
    pub accepted: PlanDocument,
    pub document: PlanDocument,
    pub deviation_ids: Vec<String>,
}

/// Build the execution view without mutating the accepted revision.
pub fn build_effective_plan(
    accepted: &PlanDocument,
    deviation_list: &[PlanDeviation],
) -> Result<EffectivePlan> {
    let mut document = accepted.clone();
    let mut deviation_ids = Vec::new();
    for deviation in deviation_list {
        deviation.validate()?;
        if deviation.kind != PlanDeviationKind::Scope
            || !matches!(
                deviation.disposition,
                PlanDeviationDisposition::AutoApproved | PlanDeviationDisposition::UserApproved
            )
        {
            continue;
        }
        let result = apply_plan_edit(
            &document,
            PlanEditRequest {
                plan_id: document.plan_id.clone(),
                expected_version: document.version,
                mutation: deviation.proposed_changes.clone(),
            },
        )?;
        document = result.document;
        deviation_ids.push(deviation.id.clone());
    }
    Ok(EffectivePlan {
        accepted: accepted.clone(),
        document,
        deviation_ids,
    })
}
