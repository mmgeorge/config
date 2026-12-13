use forge_exchange::{
    ExchangeState,
    agent::{AgentSource, AgentTask},
    approval::{ApprovalChoiceError, PermissionApprovalChoice},
};

#[test]
fn one_time_approval_cannot_persist_a_rule() {
    use forge_exchange::approval::{
        ApprovalRuleCategory, ApprovalRulePattern, PermissionDecision, PermissionRuleScope,
    };
    let choice = PermissionApprovalChoice::new(
        "read".into(),
        "Allow this file".into(),
        PermissionDecision::Allow {
            scope: PermissionRuleScope::Once,
        },
        vec![ApprovalRulePattern {
            category: ApprovalRuleCategory::Read,
            pattern: "README.md".into(),
        }],
        Vec::new(),
    );
    assert!(matches!(
        choice,
        Err(ApprovalChoiceError::UndisclosedPersistence)
    ));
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
