use super::document::{PlanDependencyChange, PlanFlow, PlanStage, PlanUsage, ProgramEntityChange};
use schemars::JsonSchema;
use serde::{Deserialize, Deserializer, Serialize};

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
    pub proposed_changes: DeviationPlanChanges,
    pub created_at_ms: i64,
    pub resolved_at_ms: Option<i64>,
}

/// Represents an omitted, cleared, or replaced nullable plan field.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize)]
#[serde(untagged)]
pub enum PatchField<T> {
    #[default]
    Missing,
    Null,
    Value(T),
}

impl<'de, T> Deserialize<'de> for PatchField<T>
where
    T: Deserialize<'de>,
{
    fn deserialize<D>(deserializer: D) -> std::result::Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        Option::<T>::deserialize(deserializer).map(|value| match value {
            Some(value) => Self::Value(value),
            None => Self::Null,
        })
    }
}

/// Complete resource values recorded in a deviation proposal.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
#[serde(default, deny_unknown_fields)]
pub struct PlanResourceSet {
    pub entity_changes: Option<Vec<ProgramEntityChange>>,
    pub dependencies: Option<Vec<PlanDependencyChange>>,
    pub flows: Option<Vec<PlanFlow>>,
}

/// A proposed rename within a plan collection.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PlanSemanticRename {
    pub from: String,
    pub to: String,
}

/// Resource renames recorded in a deviation proposal.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
#[serde(default, deny_unknown_fields)]
pub struct PlanResourceRename {
    pub entity_changes: Option<Vec<PlanSemanticRename>>,
    pub dependencies: Option<Vec<PlanSemanticRename>>,
    pub flows: Option<Vec<PlanSemanticRename>>,
}

/// Resource removals recorded in a deviation proposal.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
#[serde(default, deny_unknown_fields)]
pub struct PlanResourceDelete {
    pub entity_changes: Option<Vec<String>>,
    pub dependencies: Option<Vec<String>>,
    pub flows: Option<Vec<String>>,
}

/// Scalar plan field changes recorded in a deviation proposal.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(default, deny_unknown_fields)]
pub struct PlanFieldPatch {
    pub title: Option<String>,
    pub overview: Option<String>,
    pub usage: PatchField<PlanUsage>,
}

/// Plan changes recorded with a deviation in saved execution history.
#[derive(Clone, Debug, Default, Deserialize, Serialize, PartialEq)]
#[serde(default, deny_unknown_fields)]
pub struct DeviationPlanChanges {
    pub plan: Option<PlanFieldPatch>,
    pub rename: Option<PlanResourceRename>,
    pub set: Option<PlanResourceSet>,
    pub delete: Option<PlanResourceDelete>,
    pub stages: Option<Vec<PlanStage>>,
    pub assumptions: Option<Vec<String>>,
}
