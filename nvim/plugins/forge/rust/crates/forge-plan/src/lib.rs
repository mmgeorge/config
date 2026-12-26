//! Plan documents, captured declarations, validation and durable planning evidence.

use forge_protocol::codec;
use sha2::{Digest, Sha256};
pub mod analysis;
pub mod declaration;
mod question;
pub use question::*;
mod anchor;
pub use anchor::*;
mod state_machine;
pub use state_machine::{PlanEvent, PlanState};
pub(crate) mod verification;
pub use verification::*;
mod plan_execution;
pub use plan_execution::*;
pub mod event;
pub use event::*;
pub mod revision;
pub mod symbols;

pub mod design;
pub use declaration::calls;
pub(crate) use declaration::comment_lint;
pub use declaration::conformance;
pub(crate) use declaration::documentation;
pub(crate) use design::source_edit;
pub use design::{
    artifact as design_artifact, document as design_document, flows as design_flows, test_selection,
};

pub mod document;

pub mod implementation_report;
pub mod references;
pub mod resolution_deadline;

mod validation;
pub use design::PlanSourceDrift;
pub(crate) use design::SourceChangedError;

pub use calls::{CallKind, FunctionBehavior, FunctionBody};
pub use design::{DeclarationDesign, DeclarationFile};
pub use design_artifact::{PlanArtifact, authored_text as design_artifact_text};
pub use design_document::{DesignWalkthroughComment, PlanSection};
pub use document::*;
pub use test_selection::{
    PlanTestChange, PlanTestFile, PlanTestSelection, validate as validate_plan_tests,
};
pub use validation::PlanViolation;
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
