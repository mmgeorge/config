//! Capture direct plan-document edits without confusing them with source-file edits.

use super::{PlanId, PlanSelection, TaskCommandError, TaskSelection};
use crate::plan::PlanRecord;
use crate::task::Task;

/// Change one coherent section of the reviewed plan document.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum PlanEditChange {
    /// Rename plan declarations and their internal references.
    RenameSymbol {
        /// Identity supplied by the plan review.
        symbol: String,
        name: String,
    },
    /// Remove selected planned tests without deleting source files.
    DeleteTests {
        tests: Vec<crate::plan::PlanTestSelection>,
    },
    /// Replace the plan's check invocations and remove selected planned tests.
    UpdateChecks {
        invocations: Option<Vec<forge_protocol::checks::Invocation>>,
        tests: Vec<crate::plan::PlanTestSelection>,
    },
}

/// Retain explicit caller guards separately from captured source authority for retry comparison.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct PlanEditRequest {
    /// Saved plan selected by the review UI.
    pub(crate) plan: PlanId,
    /// Document version shown to the reviewer.
    pub(crate) expected_version: u64,
    /// Digest of the reviewed plan.
    pub(crate) digest: String,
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
    /// Get the edit captured at admission.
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
            || request.expected_version != source.document_version()
            || source.review_digest() != Some(request.digest.as_str())
        {
            return Err(TaskCommandError::PlanChanged);
        }
        source.validate_edit()?;
        let tests = match &request.change {
            PlanEditChange::RenameSymbol { symbol, name } => {
                if symbol.trim().is_empty() || name.trim().is_empty() {
                    return Err(TaskCommandError::InvalidPlanSelection);
                }
                &[][..]
            }
            PlanEditChange::DeleteTests { tests } => {
                if tests.is_empty() {
                    return Err(TaskCommandError::InvalidPlanSelection);
                }
                tests.as_slice()
            }
            PlanEditChange::UpdateChecks { tests, .. } => tests.as_slice(),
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
