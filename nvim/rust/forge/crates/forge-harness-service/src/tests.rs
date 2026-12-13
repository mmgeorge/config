use super::*;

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
