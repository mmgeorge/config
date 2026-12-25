//! Capture direct plan-document edits without confusing them with source-file edits.

use super::{PlanId, PlanSelection, TaskCommandError, TaskSelection};
use crate::plan::PlanRecord;
use crate::task::Task;
use std::collections::BTreeMap;

/// Identify an entity by semantic symbol or its newly planned name.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum PlanEntitySelection {
    /// An existing semantic identity supplied by the plan review.
    Symbol(String),
    /// A newly added entity selected by its current name.
    AddedEntity(String),
}

/// Change one coherent section of the reviewed plan document.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum PlanEditChange {
    /// Rename plan declarations and their internal references.
    RenameEntity {
        target: PlanEntitySelection,
        name: String,
    },
    /// Remove selected planned tests without deleting source files.
    DeleteTests {
        tests: Vec<crate::plan::PlanTestSelection>,
    },
    /// Update enabled checks and remove selected planned tests.
    UpdateChecks {
        invocations: Option<Vec<forge_protocol::checks::Invocation>>,
        enabled: BTreeMap<String, bool>,
        test_scopes: BTreeMap<String, crate::plan::PlanTestScope>,
        tests: Vec<crate::plan::PlanTestSelection>,
    },
}

/// Retain explicit caller guards separately from captured source authority for retry comparison.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct PlanEditRequest {
    /// Saved plan selected by the review UI.
    pub(crate) plan: PlanId,
    /// Explicit document revision, omitted only by old rename callers.
    pub(crate) expected_version: Option<u64>,
    /// Explicit submitted digest, omitted only by old rename callers.
    pub(crate) digest: Option<String>,
    /// Complete edit intent without source-file writes or execution policy.
    pub(crate) change: PlanEditChange,
}

/// Bind a direct edit to its saved source and observed task authority.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct PlanEdit {
    source: PlanSelection,
    prior: Option<TaskSelection>,
    request: PlanEditRequest,
}

impl PlanEdit {
    /// Capture the current plan and task before the edit enters the session queue.
    pub(crate) fn capture(
        plan: &PlanRecord,
        current: Option<&Task>,
        request: PlanEditRequest,
    ) -> Result<Self, TaskCommandError> {
        let source = PlanSelection::capture(plan)?;
        Self::validate_request(&source, &request)?;
        Ok(Self {
            source,
            prior: current.map(Task::selection),
            request,
        })
    }
    /// Get the plan revision the edit must still match.
    pub(crate) fn source(&self) -> &PlanSelection {
        &self.source
    }
    /// Get the task selected at admission, including explicit absence.
    pub(crate) fn prior(&self) -> Option<&TaskSelection> {
        self.prior.as_ref()
    }
    /// Get the original edit to compare against retries.
    pub(crate) fn request(&self) -> &PlanEditRequest {
        &self.request
    }
    /// Reject changed task authority without applying the edit to a newly attached task.
    pub(crate) fn validate_target(&self, current: Option<&Task>) -> Result<(), TaskCommandError> {
        crate::task_selection::validate_prior(self.prior.as_ref(), current)
    }

    fn validate_request(
        source: &PlanSelection,
        request: &PlanEditRequest,
    ) -> Result<(), TaskCommandError> {
        if source.id() != &request.plan
            || request
                .expected_version
                .is_some_and(|version| version != source.document_version())
            || request
                .digest
                .as_deref()
                .is_some_and(|digest| source.review_digest() != Some(digest))
        {
            return Err(TaskCommandError::PlanChanged);
        }
        source.validate_edit()?;
        let tests = match &request.change {
            PlanEditChange::RenameEntity { target, name } => {
                let identity = match target {
                    PlanEntitySelection::Symbol(identity)
                    | PlanEntitySelection::AddedEntity(identity) => identity,
                };
                if identity.trim().is_empty() || name.trim().is_empty() {
                    return Err(TaskCommandError::InvalidPlanSelection);
                }
                if matches!(target, PlanEntitySelection::Symbol(_))
                    && request.expected_version.is_none()
                {
                    return Err(TaskCommandError::InvalidPlanSelection);
                }
                &[][..]
            }
            PlanEditChange::DeleteTests { tests } => {
                if request.expected_version.is_none() || request.digest.is_none() {
                    return Err(TaskCommandError::InvalidPlanSelection);
                }
                if tests.is_empty() {
                    return Err(TaskCommandError::InvalidPlanSelection);
                }
                tests.as_slice()
            }
            PlanEditChange::UpdateChecks {
                invocations,
                enabled,
                test_scopes,
                tests,
            } => {
                if invocations.is_some() && (!enabled.is_empty() || !test_scopes.is_empty()) {
                    return Err(TaskCommandError::InvalidPlanSelection);
                }
                if request.expected_version.is_none() || request.digest.is_none() {
                    return Err(TaskCommandError::InvalidPlanSelection);
                }
                if enabled
                    .keys()
                    .chain(test_scopes.keys())
                    .any(|id| id.trim().is_empty())
                {
                    return Err(TaskCommandError::InvalidPlanSelection);
                }
                tests.as_slice()
            }
        };
        if tests
            .iter()
            .any(|test| test.file.trim().is_empty() || test.name.trim().is_empty())
        {
            return Err(TaskCommandError::InvalidPlanSelection);
        }
        Ok(())
    }
}
