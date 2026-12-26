use forge_harness::error::Result;
use forge_harness::plan::{
    PlanState,
    state_machine::{PlanEvent, PlanStateMachine},
};

#[test]
fn rejected_event_leaves_the_plan_unchanged() -> Result<()> {
    let mut plan = super::fixtures::draft("plan", "session")?;
    let before = plan.clone();
    assert!(PlanStateMachine::apply(&mut plan, PlanEvent::Accepted, 3).is_err());
    assert_eq!(plan, before);
    assert_eq!(plan.state, PlanState::Generating);
    Ok(())
}
