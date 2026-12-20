//! Plan documents, captured declarations, validation, scheduling and durable planning evidence.

use forge_protocol::codec;
use sha2::{Digest, Sha256};
pub mod analysis;
pub mod declaration;
mod submission;
pub use submission::SubmissionWarnings;
mod question;
pub use question::*;
mod anchor;
pub use anchor::*;
mod state_machine;
pub use state_machine::{PlanEvent, PlanState, PlanTransition};
pub mod verification;
pub use verification::*;
pub mod event;
pub use event::*;
pub mod audit;
pub mod revision;
pub mod symbols;

pub mod design;
pub use declaration::{calls, comment_lint, conformance, documentation};
pub use design::{
    artifact as design_artifact, document as design_document, flows as design_flows, source_edit,
    test_selection,
};

pub mod deviation;
pub mod document;

pub mod edit;
pub mod graph;
pub mod implementation_report;
pub mod references;
pub mod resolution;
pub mod resolution_deadline;
pub mod scheduler;

pub mod validation;
pub use design::{CapturedSourceChanged, PlanSourceDrift};

pub use audit::{
    PlanAudit, PlanAuditPathDifference, PlanAuditTask, build_plan_audit, render_plan_audit,
};
pub use calls::{CallKind, FunctionBehavior, FunctionBody};
pub use design::{DeclarationDesign, DeclarationFile, DesignPatchRequest, ParsedDeclarations};
pub use design_artifact::{PlanArtifact, authored_text as design_artifact_text};
pub use design_document::DesignWalkthroughComment;
pub use design_document::{PlanSection, PlanTestScope};
pub use deviation::{
    EffectivePlan, PlanDeviation, PlanDeviationDisposition, PlanDeviationKind,
    PlanDeviationRequest, build_effective_plan,
};
pub use document::*;
pub use edit::{
    PatchField, PlanEditRequest, PlanEditResult, PlanFieldPatch, PlanMutation, PlanMutationError,
    PlanResourceDelete, PlanResourceRename, PlanResourceSet, PlanSemanticRename, apply_plan_edit,
    apply_plan_mutation,
};
pub use graph::{PlanGraph, ResolvedPlanEntity};
pub use resolution::{
    PlanResolutionEvidence, PlanResolutionKind, PlanResolutionRecord, PlanTaskSummary,
    PlanTestSummary, build_plan_resolution,
};
pub use scheduler::{
    PlanScheduler, PlanTaskExecution, PlanTaskOutcome, PlanTaskReport, PlanTaskState,
    PlanTestResult, PlanTestStatus,
};
pub use test_selection::{
    PlanTestChange, PlanTestFile, PlanTestSelection, validate as validate_plan_tests,
};
pub use validation::{
    PlanValidationError, PlanValidationPhase, PlanViolation, validate_plan_edit,
    validate_plan_render, validate_plan_submission, validate_workspace_references,
};
/// Resolve a stable content digest for immutable plan acceptance.
pub fn digest(content: &[u8]) -> String {
    hex::encode(Sha256::digest(content))
}

/// Hash the compact JSON representation used by persisted plan identities.
pub fn digest_serialized<T: serde::Serialize + ?Sized>(value: &T) -> serde_json::Result<String> {
    digest_serialized_bytes(value).map(hex::encode)
}

/// Stream the same bytes as the compact document codec into SHA-256 without buffering them.
pub fn digest_serialized_bytes<T: serde::Serialize + ?Sized>(
    value: &T,
) -> serde_json::Result<[u8; 32]> {
    let mut digest = Sha256::new();
    codec::to_writer(&mut digest, value)?;
    Ok(digest.finalize().into())
}

pub mod error;
pub use error::PlanError;
