//! Capture saved-plan authority without selecting a newer revision when queued work starts.

use serde::{Deserialize, Serialize};

use forge_exchange::input::PlanId;

use super::TaskCommandError;
use crate::plan::{PlanRecord, PlanState};

/// Select one saved plan at the exact document, model, user, and review revision observed by its caller.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct PlanSelection {
    id: PlanId,
    session_id: String,
    document_version: u64,
    model_revision: u32,
    user_revision: u32,
    state: PlanState,
    accepted_revision: Option<u32>,
    review_digest: Option<String>,
    review_evidence: Option<ReviewFingerprint>,
}

impl PlanSelection {
    /// Capture validated authority from a saved artifact rather than a caller-supplied latest-plan flag.
    pub(crate) fn capture(plan: &PlanRecord) -> Result<Self, TaskCommandError> {
        if plan.session_id.trim().is_empty()
            || plan.accepted_revision == Some(0)
            || plan
                .review_digest
                .as_ref()
                .is_some_and(|digest| digest.trim().is_empty())
        {
            return Err(TaskCommandError::InvalidPlanSelection);
        }
        Ok(Self {
            id: PlanId::new(plan.id.clone()).map_err(|_| TaskCommandError::InvalidPlanSelection)?,
            session_id: plan.session_id.clone(),
            document_version: plan.document_version,
            model_revision: plan.model_revision,
            user_revision: plan.user_revision,
            state: plan.state,
            accepted_revision: plan.accepted_revision,
            review_digest: plan.review_digest.clone(),
            review_evidence: ReviewFingerprint::capture(plan)?,
        })
    }

    /// Get the selected artifact's validated identity.
    pub(crate) fn id(&self) -> &PlanId {
        &self.id
    }

    /// Get the exact document revision captured before queue admission.
    pub(crate) fn document_version(&self) -> u64 {
        self.document_version
    }

    /// Get the selected submitted revision independently of subsequent working edits.
    pub(crate) fn model_revision(&self) -> u32 {
        self.model_revision
    }

    /// Get the captured submitted digest for revision-checked review requests.
    pub(crate) fn review_digest(&self) -> Option<&str> {
        self.review_digest.as_deref()
    }

    /// Require an editable submitted plan rather than a historical accepted revision.
    pub(crate) fn validate_edit(&self) -> Result<(), TaskCommandError> {
        if self.state != PlanState::AwaitingReview {
            return Err(TaskCommandError::PlanChanged);
        }
        self.execution_digest().map(|_| ())
    }

    /// Require a submitted reviewable source before capturing an execution command.
    pub(crate) fn execution_digest(&self) -> Result<&str, TaskCommandError> {
        if self.model_revision == 0
            || !matches!(self.state, PlanState::AwaitingReview | PlanState::Accepted)
        {
            return Err(TaskCommandError::PlanRevisionUnavailable);
        }
        self.review_digest
            .as_deref()
            .ok_or(TaskCommandError::PlanRevisionUnavailable)
    }

    /// Require a live unaccepted source before attaching its existing lineage to this session task.
    pub(crate) fn validate_attachment(&self) -> Result<(), TaskCommandError> {
        if self.accepted_revision.is_some() {
            return Err(TaskCommandError::PlanRequiresFork);
        }
        match self.state {
            PlanState::Accepted => Err(TaskCommandError::PlanRequiresFork),
            PlanState::Cancelled => Err(TaskCommandError::PlanAttachmentUnavailable),
            PlanState::ConfiguringChecks
            | PlanState::Generating
            | PlanState::AwaitingReview
            | PlanState::Revising
            | PlanState::Failed => Ok(()),
        }
    }

    /// Reject changed content or approval state without retargeting to the newest stored artifact.
    pub(crate) fn validate(&self, plan: &PlanRecord) -> Result<(), TaskCommandError> {
        if *self != Self::capture(plan)? {
            return Err(TaskCommandError::PlanChanged);
        }
        Ok(())
    }
}

/// Bind comments, questions, answer order, and approval evidence without duplicating their bodies in command records.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct ReviewFingerprint([u8; 32]);

impl ReviewFingerprint {
    /// Capture deterministic normalized review evidence independently of the plan's content digest.
    fn capture(plan: &PlanRecord) -> Result<Option<Self>, TaskCommandError> {
        plan.review
            .as_ref()
            .map(|review| {
                forge_plan::digest_serialized_bytes(review)
                    .map(Self)
                    .map_err(|_| TaskCommandError::StateUnavailable)
            })
            .transpose()
    }
}
