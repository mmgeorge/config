use super::*;

/// Keep the lease's exact session identity and distinguish ordinary initialization errors.
#[test]
fn initialization_preserves_recovery_information() {
    let conflict = anyhow::Error::new(SessionLeaseConflict {
        session_id: "held".into(),
    });
    let response = initialize_failure(4, &conflict);
    let error = response.error().unwrap();
    assert_eq!(error.code, "session_lease_conflict");
    assert_eq!(error.data, Some(json!({"session_id":"held"})));
    let ordinary = initialize_failure(5, &anyhow::anyhow!("missing schema"));
    assert_eq!(ordinary.error().unwrap().code, "initialize_failed");
    assert!(ordinary.error().unwrap().message.contains("missing schema"));
}

/// Preserve undo aliases and the durable command record in one control reply.
#[test]
fn command_projection_retains_receipt() {
    let response = command_response(
        RuntimeMethod::SessionCommandApply,
        service::CommandCompletion {
            id: "undo-id".into(),
            body: json!({"restored":true}),
            receipt: json!({"sequence":3}),
        },
    );
    assert_eq!(
        response,
        json!({"id":"undo-id","operation_id":"undo-id","state":"completed","action":"undo",
        "restored":true,"command_result":{"sequence":3}})
    );
}
