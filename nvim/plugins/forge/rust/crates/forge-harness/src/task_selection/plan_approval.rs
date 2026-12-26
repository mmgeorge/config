//! Capture approval intent independently of mutable plan selection and task replacement.

use serde::{Deserialize, Serialize};

use forge_exchange::input::ApprovalQuestionSetId;

use super::{PlanSelection, TaskCommandError, TaskSelection};
use crate::plan::{PlanElicitation, PlanRecord};
use crate::task::{ExecuteSelection, Task};

/// Bind an execute request to its selected plan/evidence and the task it may replace.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub(crate) struct PlanExecutionSelection {
    source: PlanSelection,
    prior: Option<TaskSelection>,
    request: ExecuteSelection,
    /// Answered review questions that approval must still match.
    questions: Option<PlanQuestionSetSelection>,
}

impl PlanExecutionSelection {
    /// Capture the source and replacement authority once before asynchronous command admission.
    pub(crate) fn capture(
        plan: &PlanRecord,
        current: Option<&Task>,
        request: ExecuteSelection,
    ) -> Result<Self, TaskCommandError> {
        let source = PlanSelection::capture(plan)?;
        let digest = source.execution_digest()?;
        if request
            .plan_id
            .as_deref()
            .is_some_and(|id| id != source.id().as_str())
            || request
                .digest
                .as_deref()
                .is_some_and(|expected| expected != digest)
        {
            return Err(TaskCommandError::PlanChanged);
        }
        if request
            .saved_source_digest
            .as_ref()
            .is_some_and(|digest| digest.trim().is_empty())
            || request.annotations.iter().any(|annotation| {
                annotation.start_line == 0
                    || annotation.start_line > annotation.end_line
                    || (annotation.body.trim().is_empty() && annotation.attachments.is_empty())
            })
        {
            return Err(TaskCommandError::InvalidPlanSelection);
        }
        Ok(Self {
            source,
            prior: current.map(Task::selection),
            request,
            questions: None,
        })
    }

    /// Capture approval of a plan whose review questions the user has answered.
    pub(crate) fn capture_answered(
        plan: &PlanRecord,
        current: Option<&Task>,
        questions: PlanQuestionSetSelection,
    ) -> Result<Self, TaskCommandError> {
        let mut selection = Self::capture(
            plan,
            current,
            ExecuteSelection {
                plan_id: Some(plan.id.clone()),
                ..Default::default()
            },
        )?;
        selection.questions = Some(questions);
        Ok(selection)
    }

    /// Get the saved plan selection that approval must revalidate before saving.
    pub(crate) fn source(&self) -> &PlanSelection {
        &self.source
    }

    /// Get the captured task replacement target, including the absence of a task.
    pub(crate) fn prior(&self) -> Option<&TaskSelection> {
        self.prior.as_ref()
    }

    /// Get the answered review questions named by the request.
    pub(crate) fn questions(&self) -> Option<&PlanQuestionSetSelection> {
        self.questions.as_ref()
    }

    /// Get the request this selection was captured from.
    #[cfg(test)]
    pub(crate) fn request(&self) -> &ExecuteSelection {
        &self.request
    }

    /// Require the task selected at admission, rather than replacing whichever task is current later.
    pub(crate) fn validate_target(&self, current: Option<&Task>) -> Result<(), TaskCommandError> {
        crate::task_selection::validate_prior(self.prior.as_ref(), current)
    }

    /// Name the captured plan and digest, even when the request left them to the current plan.
    pub(crate) fn normalized_request(&self) -> ExecuteSelection {
        let mut request = self.request.clone();
        request.plan_id = Some(self.source.id().as_str().into());
        request.digest = Some(
            self.source
                .execution_digest()
                .expect("execution selection capture validates a submitted source")
                .into(),
        );
        request
    }
}

/// Bind pending approval to the exact committed question set and answer revision.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub(crate) struct PlanQuestionSetSelection {
    id: ApprovalQuestionSetId,
    answer_revision: u64,
}

impl PlanQuestionSetSelection {
    /// Capture the committed question identity and answers without retargeting later ones.
    pub(crate) fn capture(elicitation: &PlanElicitation) -> Result<Self, TaskCommandError> {
        Ok(Self {
            id: ApprovalQuestionSetId::new(elicitation.question_set.id.clone())
                .map_err(|_| TaskCommandError::InvalidPlanSelection)?,
            answer_revision: elicitation.answer_revision,
        })
    }

    /// Require the same question set and answer revision before a continuation may apply.
    pub(crate) fn validate(&self, elicitation: &PlanElicitation) -> Result<(), TaskCommandError> {
        if self.id.as_str() != elicitation.question_set.id
            || self.answer_revision != elicitation.answer_revision
        {
            return Err(TaskCommandError::PlanChanged);
        }
        Ok(())
    }

    /// Get the exact pending question set identity.
    pub(crate) fn id(&self) -> &ApprovalQuestionSetId {
        &self.id
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn captured_execution_rejects_changed_targets_and_invalid_requests() -> crate::error::Result<()>
    {
        let plan = PlanRecord {
            id: "selected".into(),
            session_id: "session".into(),
            request: "Design".into(),
            state: crate::plan::PlanState::AwaitingReview,
            working_path: "working.json".into(),
            document_version: 1,
            model_revision: 1,
            user_revision: 0,
            review_digest: Some("digest".into()),
            created_at_ms: 1,
            updated_at_ms: 1,
            title: String::new(),
            submitted_version: None,
            accepted_revision: None,
            manual_changes: Vec::new(),
            unplaced_review_comments: Vec::new(),
            accepted_digest: None,
            review: None,
            generation: Default::default(),
        };
        let (_root, _store, tasks) = crate::session::tasks::SessionTasks::test_goal();
        let task = tasks.current()?.unwrap();
        let request = ExecuteSelection::default();
        let existing = PlanExecutionSelection::capture(&plan, Some(&task), request.clone())?;
        assert!(matches!(
            existing.validate_target(None),
            Err(TaskCommandError::MissingTask)
        ));
        let absent = PlanExecutionSelection::capture(&plan, None, request.clone())?;
        assert!(matches!(
            absent.validate_target(Some(&task)),
            Err(TaskCommandError::Changed)
        ));
        let mut changed = plan.clone();
        changed.review_digest = Some("new-digest".into());
        assert!(matches!(
            absent.source().validate(&changed),
            Err(TaskCommandError::PlanChanged)
        ));
        assert_eq!(
            existing.normalized_request().plan_id.as_deref(),
            Some("selected")
        );
        assert_eq!(
            existing.normalized_request().digest.as_deref(),
            Some("digest")
        );
        let invalid_range = ExecuteSelection {
            annotations: vec![crate::plan::PlanAnnotationInput {
                start_line: 0,
                end_line: 1,
                body: "Invalid range".into(),
                attachments: Vec::new(),
                thread_context: None,
                review: None,
                diff: None,
            }],
            ..Default::default()
        };
        assert!(matches!(
            PlanExecutionSelection::capture(&plan, Some(&task), invalid_range),
            Err(TaskCommandError::InvalidPlanSelection)
        ));
        let mut invalid = plan.clone();
        invalid.accepted_revision = Some(0);
        assert!(PlanExecutionSelection::capture(&invalid, Some(&task), request.clone()).is_err());
        invalid = plan;
        invalid.state = crate::plan::PlanState::Generating;
        assert!(PlanExecutionSelection::capture(&invalid, Some(&task), request).is_err());
        Ok(())
    }
}
