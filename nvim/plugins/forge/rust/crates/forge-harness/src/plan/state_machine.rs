use super::PlanRecord;
use crate::error::Result;
pub use forge_plan::PlanEvent;

/// Apply validated lifecycle changes to the session state's plan record.
pub struct PlanStateMachine;

impl PlanStateMachine {
    pub fn apply(plan: &mut PlanRecord, event: PlanEvent, now_ms: i64) -> Result<()> {
        plan.state =
            plan.state
                .transition(event, plan.model_revision, plan.review_digest.as_deref())?;
        plan.updated_at_ms = now_ms;
        Ok(())
    }
}
