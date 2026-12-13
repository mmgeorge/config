use anyhow::Result;
use forge_exchange::{
    ExchangeState,
    agent::{AgentSource, AgentTask},
    approval::{ApprovalChoiceError, PermissionApprovalChoice},
    input::{
        InputDraft, InputIntent, InputMessage, InputPurpose, PromptId, ProviderInput,
        UserInputContent,
    },
    question::{QuestionAnswer, QuestionDelivery, QuestionResolution, QuestionSnapshot},
};

#[test]
fn prompt_identity_stays_out_of_queue_and_provider_bytes() -> anyhow::Result<()> {
    let mut message = InputMessage::queued(InputDraft {
        id: "input".into(),
        text: "admitted text".into(),
        purpose: InputPurpose::User,
        attachments: Vec::new(),
        config: None,
        intent: InputIntent::Auto,
    });
    let queue_bytes = serde_json::to_vec(&message)?;
    let provider_bytes = serde_json::to_vec(&ProviderInput::from_message(&message))?;
    let prompt = PromptId::new(42)?;
    message.bind_prompt(prompt);
    let input = ProviderInput::from_message(&message);
    assert_eq!(input.authored_prompt_id(), Some(prompt));
    assert_eq!(serde_json::to_vec(&message)?, queue_bytes);
    assert_eq!(serde_json::to_vec(&input)?, provider_bytes);
    assert_eq!(
        serde_json::from_slice::<InputMessage>(&queue_bytes)?.prompt_id(),
        None
    );
    assert_eq!(
        serde_json::from_slice::<ProviderInput>(&provider_bytes)?.authored_prompt_id(),
        None
    );
    Ok(())
}

#[test]
fn malformed_question_content_never_becomes_text() {
    for encoded in [
        serde_json::json!({"kind":"question_response", "text":"JSON"}),
        serde_json::json!({"kind":"question_response", "responses":[{"answer":"JSON"}]}),
        serde_json::json!({"kind":"user_text", "text":"JSON", "responses":[]}),
    ] {
        assert!(serde_json::from_value::<UserInputContent>(encoded).is_err());
    }
}

#[test]
fn restored_choice_must_disclose_rule_persistence() -> anyhow::Result<()> {
    let mut saved = serde_json::json!({
        "choice_id": "read",
        "label": "Allow this file",
        "decision": {"Allow": {"scope": "ExactRule"}},
        "rules": [{"category": "Read", "pattern": "README.md"}],
        "directory_grants": []
    });
    let choice: PermissionApprovalChoice = serde_json::from_value(saved.clone())?;
    assert_eq!(choice.rules()[0].category.saved_category(), "read");
    assert_eq!(serde_json::to_value(choice)?, saved);

    saved["decision"]["Allow"]["scope"] = "Once".into();
    let error = serde_json::from_value::<PermissionApprovalChoice>(saved).unwrap_err();
    assert_eq!(
        error.to_string(),
        ApprovalChoiceError::UndisclosedPersistence.to_string()
    );
    Ok(())
}

#[test]
fn saved_required_question_preserves_the_stop_after_an_answer() -> Result<()> {
    let mut snapshot: QuestionSnapshot = serde_json::from_value(serde_json::json!({
        "revision": 4,
        "questions": [{
            "id": "question",
            "exchange_id": "exchange",
            "task_id": "task",
            "phase": "review",
            "requirement": "required",
            "content": {
                "revision": 1, "header": "Strategy", "question": "Which path?", "options": []
            },
            "previous": [],
            "resolution": {"kind": "pending"},
            "discussion": []
        }]
    }))?;
    assert!(snapshot.required_pending());
    assert_eq!(snapshot.questions[0].delivery, QuestionDelivery::Message);
    assert_eq!(
        snapshot.questions[0].phase,
        Some(forge_exchange::task::TaskPhase::Review)
    );
    snapshot.questions[0].resolution = QuestionResolution::Answered {
        answer: QuestionAnswer::Other {
            text: "North".into(),
        },
        message_id: "answer".into(),
    };
    assert!(!snapshot.required_pending());
    assert!(snapshot.required_in_exchange("exchange"));
    assert!(!snapshot.required_in_exchange("other"));
    assert!(snapshot.prompt_questions().questions.is_empty());
    Ok(())
}

fn settled_task(state: ExchangeState, cancelled_by: Option<AgentSource>) -> AgentTask {
    AgentTask {
        id: "task".into(),
        session_id: "session".into(),
        agent_id: "agent".into(),
        operation_id: "operation".into(),
        ordinal: 1,
        source: AgentSource::Model,
        parent_exchange_id: "parent".into(),
        message: "inspect".into(),
        state,
        final_response: None,
        error: None,
        parent_reported: false,
        cancelled_by,
        created_at_ms: 1,
        last_activity_at_ms: None,
        completed_at_ms: Some(2),
    }
}

/// Only a cancel the parent's own model requested leaves its waiting parent asleep.
#[test]
fn only_a_model_interrupt_withholds_the_parent_continuation() {
    assert!(settled_task(ExchangeState::Complete, None).starts_parent_continuation());
    assert!(settled_task(ExchangeState::Failed, None).starts_parent_continuation());
    assert!(
        settled_task(ExchangeState::Cancelled, Some(AgentSource::User))
            .starts_parent_continuation()
    );
    assert!(
        !settled_task(ExchangeState::Cancelled, Some(AgentSource::Model))
            .starts_parent_continuation()
    );
}
