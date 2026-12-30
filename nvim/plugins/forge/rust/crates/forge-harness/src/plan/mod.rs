//! Shared plan data, transitions, and file-backed artifacts.

pub use forge_plan::{
  ExchangeAnchor, ExchangeBoundary, ExchangePlanEvent, ExecutionRevision, PlanAnnotation,
  PlanAnnotationInput, PlanAnnotationSubject, PlanEventContent, PlanLifecycleKind,
  PlanLifecycleRecord, PlanQuestion, PlanQuestionOption, PlanQuestionResponse, PlanQuestionSet,
  PlanSection, PlanTestSelection,
  calls::{FunctionBehavior, FunctionBody},
  design::{DeclarationDesign, DeclarationFile},
  design_artifact::{self, PlanArtifact, authored_text as design_artifact_text},
  design_document::DesignWalkthroughComment,
  digest,
  document::{self, *},
  test_selection,
};
pub(crate) use {
  forge_plan::{
    PlanViolation,
    design::{self, PlanSourceDrift},
    references, resolution_deadline,
  },
  forge_plan_review::{design_review, review_cache, revision},
};

mod checks;
pub(crate) use forge_plan_review::{DefinitionLocation, WorkspaceDefinition};
mod prompt;
pub(crate) use review_cache::PlanReviewRevision;
pub(crate) mod review_document;
pub use forge_plan::{
  PlanExecutionLifecycleEvent, PlanExecutionLifecycleRecord, PlanExecutionRecord,
  PlanExecutionState,
};
pub mod state_machine;
pub(crate) use {
  forge_plan::PlanElicitation,
  forge_plan_review::RenderedPlan,
  prompt::{PlanPrompt, step as task_step, with_unplaced_comments},
};
pub use {forge_plan::PlanState, forge_plan_review::PlanNavigationIndex};
mod record;
pub use record::PlanRecord;
#[cfg(test)]
pub(crate) use record::fixture_plan;
pub(crate) use record::{ArtifactSummary, PlanGeneration, PlanReview};

mod file_store;
/// Setup and inspection for disposable plan fixtures.
#[cfg(feature = "test-fixtures")]
pub mod fixtures;
pub(crate) mod paths;
pub(crate) use file_store::{
  PlanAuthoringScope, PlanEditChange, PlanFileStore, PlanFileWrite, PlanRevisionWrite, WorkspaceDesign,
  capture_store, comparison, implementation_report, remove_session_plan_files,
  remove_unreachable_submitted_revision, resolve_annotations,
  review_comments::saved_review_comments, review_source, workspace_source,
};
pub use file_store::{ReviewAnnotation, analysis};
