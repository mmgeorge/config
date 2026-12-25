//! Resume a specific plan or set of questions.

use serde::{Deserialize, Serialize};

use super::{
    PlanExecutionSelection, PlanQuestionSetSelection, PlanSelection, TaskCommandError,
    TaskSelection,
};
use forge_exchange::Exchange;
use forge_exchange::task::TaskTurnId;

use crate::task::Task;

/// Keep the plan or question revision chosen when the user requested a resume.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct ResumeWorkflowRequest {
    /// Selected plan or question set and its revision.
    pub(crate) target: WorkflowSelection,
    /// Explicit caller instruction for the resumed workflow, when supplied.
    pub(crate) message: Option<String>,
}

/// Select saved-plan approval or explicitly scoped questions.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "owner", content = "selection", rename_all = "snake_case")]
pub(crate) enum WorkflowSelection {
    /// Reuse the captured execution approval gate for a submitted plan.
    Plan(Box<PlanExecutionSelection>),
    /// Revalidate the question-set revision before advancing its workflow.
    Questions(QuestionSelection),
}

impl ResumeWorkflowRequest {
    /// Get the plan approval selected directly or through its review questions.
    pub(crate) fn execution(&self) -> Option<&PlanExecutionSelection> {
        match &self.target {
            WorkflowSelection::Plan(selection) => Some(selection),
            WorkflowSelection::Questions(QuestionSelection {
                workflow: QuestionWorkflow::PlanReview(selection),
                ..
            }) => Some(selection),
            WorkflowSelection::Questions(_) => None,
        }
    }
}

impl WorkflowSelection {
    /// Get the selected exchange when resuming after questions.
    pub(crate) fn question_exchange(&self) -> Option<&ExchangeSelection> {
        match self {
            Self::Questions(QuestionSelection {
                workflow: QuestionWorkflow::Exchange(exchange),
                ..
            }) => Some(exchange),
            _ => None,
        }
    }
}

pub(crate) use forge_exchange::input::ExchangeSelection;

impl QuestionWorkflow {
    /// Capture the exchange, its current task, and its completed turn.
    pub(crate) fn for_exchange(exchange: &Exchange, task: Option<&Task>) -> Self {
        Self::Exchange(ExchangeSelection {
            id: exchange.id.clone().into(),
            task: task.map(Task::selection),
            completed_turn: TaskTurnId {
                exchange_ordinal: exchange.ordinal,
                turn_ordinal: exchange.turn.len(),
            },
            state: exchange.state(),
        })
    }
}

/// Reject a resume request if the exchange has advanced or its task has changed.
pub(crate) fn validate_question_exchange(
    selected: &ExchangeSelection,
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
    super::validate_prior(selected.task.as_ref(), task)
}

/// Keep the selected question revision with the plan or exchange it belongs to.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct QuestionSelection {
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
    Exchange(ExchangeSelection),
}
