use forge_exchange::approval::{ApprovalChoiceError, PermissionApprovalChoice};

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
