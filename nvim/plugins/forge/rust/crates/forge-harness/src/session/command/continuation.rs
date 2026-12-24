//! Capture the plan or question revision selected by a continuation request.

use serde::{Deserialize, Serialize};

use super::{
    PlanExecutionSelection, PlanQuestionSetSelection, PlanSelection, TaskCommandError,
    TaskSelection,
};
use crate::session::Exchange;
use crate::session::tasks::{Task, TaskTurnId};

/// Continue exactly the workflow object selected at admission.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct WorkflowContinuationRequest {
    /// Captured source and revision; execution must never select a newer object.
    pub(crate) target: WorkflowContinuationTarget,
    /// Explicit caller instruction for the resumed workflow, when supplied.
    pub(crate) message: Option<String>,
}

/// Select saved-plan approval or explicitly scoped questions.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "owner", content = "selection", rename_all = "snake_case")]
pub(crate) enum WorkflowContinuationTarget {
    /// Reuse the captured execution approval gate for a submitted plan.
    Plan(Box<PlanExecutionSelection>),
    /// Revalidate the question-set revision before advancing its workflow.
    Questions(QuestionContinuationSelection),
}

impl WorkflowContinuationRequest {
    pub(crate) fn question_exchange(&self) -> Option<&ExchangeContinuationSelection> {
        match &self.target {
            WorkflowContinuationTarget::Questions(QuestionContinuationSelection {
                workflow: QuestionWorkflow::Exchange(exchange),
                ..
            }) => Some(exchange),
            _ => None,
        }
    }

    /// Get the plan approval selected directly or through its review questions.
    pub(crate) fn execution(&self) -> Option<&PlanExecutionSelection> {
        match &self.target {
            WorkflowContinuationTarget::Plan(selection) => Some(selection),
            WorkflowContinuationTarget::Questions(QuestionContinuationSelection {
                workflow: QuestionWorkflow::PlanReview(selection),
                ..
            }) => Some(selection),
            WorkflowContinuationTarget::Questions(_) => None,
        }
    }
}

pub(crate) use forge_exchange::input::ExchangeContinuationSelection;

impl QuestionWorkflow {
    pub(crate) fn for_exchange(exchange: &Exchange, task: Option<&Task>) -> Self {
        Self::Exchange(ExchangeContinuationSelection {
            id: exchange.id.clone().into(),
            task: task.map(|task| TaskSelection::capture(task).0),
            completed_turn: TaskTurnId {
                exchange_ordinal: exchange.ordinal,
                turn_ordinal: exchange.turn.len(),
            },
            state: exchange.state(),
        })
    }
}

/// Reject a continuation if the exchange has advanced or its task has changed.
pub(crate) fn validate_question_exchange(
    selected: &ExchangeContinuationSelection,
    exchange: &Exchange,
    task: Option<&Task>,
) -> Result<(), TaskCommandError> {
    if selected.id.as_str() != exchange.id
        || selected.state != exchange.state()
        || selected.completed_turn.exchange_ordinal != exchange.ordinal
        || selected.completed_turn.turn_ordinal != exchange.turn.len()
    {
        return Err(TaskCommandError::Changed);
    }
    match &selected.task {
        Some(selected) => TaskSelection::validate_selected(selected, task),
        None if task.is_none() => Ok(()),
        None => Err(TaskCommandError::Changed),
    }
}

/// Bind an explicit question continuation to the exact question revision and owning workflow.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct QuestionContinuationSelection {
    /// Committed content and answer revision selected by the question UI.
    pub(crate) questions: PlanQuestionSetSelection,
    /// Workflow source captured alongside the selected question state.
    pub(crate) workflow: QuestionWorkflow,
}

/// Preserve the distinction between review decisions, planning questions, and exchange questions.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "owner", content = "selection", rename_all = "snake_case")]
pub(crate) enum QuestionWorkflow {
    /// Approval decisions reuse ExecutePlan and do not approve automatically when answers arrive.
    PlanReview(Box<PlanExecutionSelection>),
    /// Planning decisions advance only the selected plan and its current task.
    Plan {
        source: PlanSelection,
        task: TaskSelection,
    },
    /// Clarification decisions belong to the selected existing exchange.
    Exchange(ExchangeContinuationSelection),
}
