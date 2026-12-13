use super::PlanRecord;
use anyhow::Result;
pub use forge_plan::PlanEvent;

/// Apply validated lifecycle changes to the broker's plan record.
pub struct PlanStateMachine;

impl PlanStateMachine {
    pub fn apply(plan: &mut PlanRecord, event: PlanEvent, now_ms: i64) -> Result<()> {
        let transition =
            plan.state
                .transition(event, plan.model_revision, plan.review_digest.as_deref())?;
        plan.state = transition.next_state;
        if transition.clear_elicitation {
            plan.elicitation = None;
        }
        plan.updated_at_ms = now_ms;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::plan::{PlanElicitation, PlanFileStore, PlanQuestion, PlanQuestionSet, PlanState};

    #[test]
    fn rejected_event_leaves_the_clock_and_pending_question_unchanged() -> Result<()> {
        let directory = tempfile::tempdir()?;
        crate::checks::configure_fixture(directory.path());
        let files = PlanFileStore::new(directory.path().join("storage"), directory.path())?;
        let mut plan = files
            .prepare_entry("session", "Choose a name".into(), None, 1)?
            .record;
        let pending = PlanElicitation::new(PlanQuestionSet {
            id: "naming".into(),
            questions: vec![PlanQuestion {
                id: "name".into(),
                header: "Name".into(),
                question: "What name should the project use?".into(),
                options: Vec::new(),
                allow_freeform: true,
            }],
        });
        plan.elicitation = Some(pending.clone());
        PlanStateMachine::apply(&mut plan, PlanEvent::QuestionAsked, 2)?;
        assert!(PlanStateMachine::apply(&mut plan, PlanEvent::Accepted, 3).is_err());
        assert_eq!(plan.state, PlanState::AwaitingInput);
        assert_eq!(plan.updated_at_ms, 2);
        assert_eq!(plan.elicitation.as_ref(), Some(&pending));

        PlanStateMachine::apply(&mut plan, PlanEvent::FeedbackConsumed, 4)?;
        assert_eq!(plan.state, PlanState::Generating);
        assert_eq!(plan.updated_at_ms, 4);
        assert!(plan.elicitation.is_none());
        Ok(())
    }
}
