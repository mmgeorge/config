use forge_protocol::contract::validate;

use serde_json::json;

#[test]
fn event_vocabulary_rejects_unknown_names_and_nested_payloads() {
    assert!(validate("session", "unregistered", &json!({})).is_err());
    assert!(validate("session", "provider_event", &json!({"kind":"unregistered"})).is_err());
    assert!(
        validate(
            "session",
            "document_changed",
            &json!({"session_id":"session", "revision":-1})
        )
        .is_err()
    );
    assert!(validate("session", "exchange_updated", &json!([])).is_err());
    assert!(
        validate(
            "provider",
            "prompt_submission",
            &json!({"data":{"document":"doc","token":"1","state":"accepted"}})
        )
        .is_err()
    );
    validate(
        "provider",
        "prompt_submission",
        &json!({"data":{"document":"doc","token":1,"state":"accepted"}}),
    )
    .unwrap();
    validate(
        "provider",
        "runtime_resolved",
        &json!({"data":{"session_id":"session","provider":"Fixture Provider","model":null}}),
    )
    .unwrap();
    validate(
        "provider",
        "prompt_submission",
        &json!({"data":{"document":null,"token":2,"state":"accepted"}}),
    )
    .unwrap();
    assert!(
        validate(
            "provider",
            "prompt_submission",
            &json!({"data":{"document":null,"token":"2","state":"accepted"}}),
        )
        .is_err()
    );
}
