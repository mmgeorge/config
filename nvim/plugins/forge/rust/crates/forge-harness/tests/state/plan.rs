use forge_harness::error::Result;
use forge_harness::{
    plan::{
        PlanElicitation, PlanQuestion, PlanQuestionResponse, PlanQuestionSet, PlanReview,
        PlanState,
        state_machine::{PlanEvent, PlanStateMachine},
    },
    session::{ApprovalMode, ResolutionSource},
};

#[test]
fn rejected_event_leaves_the_clock_and_pending_question_unchanged() -> Result<()> {
    let mut plan = super::persistence::draft("plan", "session")?;
    plan.request = "Choose a name".into();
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

#[test]
fn input_timeout_preserves_confirmed_answers_and_marks_automatic_fallbacks() {
    let choice = |id: &str, header: &str, question: &str, options: &[(&str, &str)]| PlanQuestion {
        id: id.into(),
        header: header.into(),
        question: question.into(),
        allow_freeform: true,
        options: options
            .iter()
            .map(|(label, description)| forge_plan::PlanQuestionOption {
                label: (*label).into(),
                description: (*description).into(),
                recommended: false,
            })
            .collect(),
    };
    let questions = PlanQuestionSet {
        id: "choices".into(),
        questions: vec![
            choice(
                "confirmed",
                "Confirmed",
                "Which format?",
                &[("A", "A"), ("B", "B")],
            ),
            choice(
                "default",
                "Default",
                "Which option?",
                &[("First", "First"), ("Second (Recommended)", "Second")],
            ),
            choice("freeform", "Freeform", "What name?", &[]),
        ],
    };
    let mut elicitation = PlanElicitation::new(questions.normalize().unwrap());
    elicitation
        .answer(
            "confirmed",
            PlanQuestionResponse::Selected {
                option: "B".into(),
                feedback: Some("keep note".into()),
            },
        )
        .unwrap();
    elicitation.expire().unwrap();
    assert_eq!(elicitation.answer[0].source, ResolutionSource::User);
    assert!(
        matches!(&elicitation.answer[0].response, PlanQuestionResponse::Selected {feedback:Some(note),..} if note == "keep note")
    );
    assert!(
        matches!(&elicitation.answer[1].response, PlanQuestionResponse::Selected {option,..} if option == "Second (Recommended)")
    );
    assert_eq!(elicitation.answer[1].source, ResolutionSource::Timeout);
    assert_eq!(
        elicitation.answer[2].response,
        PlanQuestionResponse::Skipped
    );
    assert!(elicitation.current_question().is_none());
    assert!(elicitation.feedback().contains("not user answers"));
    assert!(elicitation.feedback().contains("[automatic timeout]"));
    let mut fallback = PlanElicitation::new(elicitation.question_set.clone());
    fallback.question_set.questions[1].options[1].recommended = false;
    fallback.expire().unwrap();
    assert!(
        matches!(&fallback.answer[1].response, PlanQuestionResponse::Selected {option,..} if option == "First")
    );
    let mut acceptance =
        PlanReview::new("digest".into(), &[ApprovalMode::Ask, ApprovalMode::Ask]).unwrap();
    acceptance
        .elicitation
        .start_timeout(Default::default(), 0)
        .unwrap();
    assert!(acceptance.elicitation.deadline.is_none());
    assert!(acceptance.elicitation.expire().is_err());
}
