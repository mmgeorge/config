//! Drive one foreground request from admission through native collection and settlement.

mod active;
pub(super) mod admission;
pub(super) mod cancellation;
mod completion;
pub(super) mod failure;
mod foreground;
pub(super) mod goal_effect;
mod local;
pub(super) mod plan_effect;
mod settlement;
mod step;
pub(super) mod undo;
pub(super) mod workspace;

pub(crate) use active::ActiveExchange;
pub(crate) use admission::ForegroundAdmission;
pub(crate) use failure::ForegroundFailureContext;
pub(crate) use foreground::{
    DispatchStage, ForegroundTransaction, OwnedForegroundTransaction, TurnTransaction,
    TurnWaitDetails,
};
pub(crate) use plan_effect::{CommittedPlanSubmission, PlanQuestionResult, PlanSubmissionResult};
pub(crate) use settlement::ForegroundFinalization;
