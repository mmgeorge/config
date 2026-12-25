//! Shared plan data, transitions, and file-backed artifacts.

pub use forge_plan::audit::{PlanAudit, PlanAuditPathDifference, PlanAuditTask, PlanTaskState};
pub use forge_plan::calls::{CallKind, FunctionBehavior, FunctionBody};
pub use forge_plan::design::{SourceChangedError, PlanSourceDrift};
pub use forge_plan::design::{DeclarationDesign, DeclarationFile, ParsedDeclarations};
pub use forge_plan::design_artifact::{PlanArtifact, authored_text as design_artifact_text};
pub use forge_plan::design_document::DesignWalkthroughComment;
pub use forge_plan::design_document::PlanTestScope;
pub use forge_plan::deviation::{PlanDeviation, PlanDeviationDisposition, PlanDeviationKind};
pub use forge_plan::document::*;
pub use forge_plan::graph::{PlanGraph, ResolvedPlanEntity};
pub use forge_plan::resolution::{
    PlanResolutionKind, PlanResolutionRecord, PlanTaskSummary, PlanTestSummary,
};
pub use forge_plan::validation::{
    PlanValidationError, PlanValidationPhase, PlanViolation, validate_plan_edit,
    validate_plan_render, validate_plan_submission,
};
pub use forge_plan::{
    DeclarationMismatch, ElicitationPurpose, ExchangeAnchor, ExchangeBoundary, ExchangePlanEvent,
    ExecutionRevision, ManualCheckResult, PlanAnnotation, PlanAnnotationInput,
    PlanAnnotationSubject, PlanEventContent, PlanLifecycleKind, PlanLifecycleRecord,
    PlanNavigationAnchor, PlanQuestion, PlanQuestionAnswer, PlanQuestionLedger, PlanQuestionOption,
    PlanQuestionResolution, PlanQuestionResolutionKind, PlanQuestionResponse, PlanQuestionSet,
    PlanReviewReferenceKind, PlanReviewTarget, PlanSection,
    ReviewDiffExcerpt, SubmissionWarnings, VerificationReport, VerificationStatus,
    conformance, design, design_artifact, digest, document, references, resolution_deadline,
    test_selection,
};
pub use forge_plan::{PlanTestChange, PlanTestFile, PlanTestSelection, validate_plan_tests};

pub(crate) use forge_plan_review::{design_review, review_cache, revision};

mod checks;
pub use forge_plan_review::{DefinitionLocation, WorkspaceDefinition};
mod prompt;
pub(crate) use review_cache::PlanReviewRevision;
pub(crate) mod review_document;
pub use forge_plan::{
    PlanExecutionLifecycleEvent, PlanExecutionLifecycleRecord, PlanExecutionRecord,
    PlanExecutionState,
};
pub mod state_machine;
pub use forge_plan_review::{
    PlanNavigationIndex, RenderedPlan, render_plan, render_plan_at, render_plan_delta,
};
pub use prompt::{PlanExecutionPromptKind, PlanPrompt};
pub(crate) use prompt::{
    check_edits, removed_test_edits, step as task_step, test_scope_edits,
    with_unplaced_comments,
};

pub use forge_plan::PlanState;
pub use forge_plan::PlanElicitation;
mod record;
pub use record::{ArtifactSummary, PlanGeneration, PlanRecord, PlanReview};
pub(crate) use record::record_manual_changes;
#[cfg(test)]
pub(crate) use record::fixture_plan;

mod file_store;
pub use file_store::{
    PlanCacheCounts, PlanFileStore, ReviewAnnotation, ReviewAnnotationAnchor,
    validate_workspace_references, workspace_source,
};
pub(crate) use file_store::{
    PlanAuthoringScope, PlanCheckSelection, PlanSubmissionSource,
    WorkingDocumentCommit, WorkingDocumentGuard, WorkspaceDesign, analysis, capture_store,
    comparison, implementation_report, remove_session_plan_files, remove_unreachable_submitted_revision,
    resolve_annotations, review_comments, review_source,
};
