use forge_protocol::message::{Message, Response};
use serde_json::{Value, json};

#[test]
fn null_results_and_structured_failures_remain_distinct() {
    let success = Response::success(7, Value::Null).unwrap();
    let encoded = serde_json::to_string(&success).unwrap();
    assert_eq!(encoded, r#"{"id":7,"result":null}"#);
    let decoded: Response = serde_json::from_str(&encoded).unwrap();
    assert_eq!(decoded.result(), Some(&Value::Null));
    assert!(decoded.error().is_none());
    let replay = success.for_request(9);

    assert_eq!(
        serde_json::to_string(&replay).unwrap(),
        r#"{"id":9,"result":null}"#,
    );

    let failure = Response::failure_with_data(8, "conflict", "lease held", json!({"owner":"a"}));
    let encoded = serde_json::to_string(&failure).unwrap();
    let decoded: Response = serde_json::from_str(&encoded).unwrap();
    assert!(decoded.result().is_none());
    let error = decoded.error().unwrap();
    assert_eq!(error.code, "conflict");
    assert_eq!(error.data.as_ref().unwrap()["owner"], "a");
    let replay = failure.for_request(10);

    assert_eq!(
        serde_json::to_value(&replay).unwrap(),
        json!({"id":10,"error":{"code":"conflict","message":"lease held","data":{"owner":"a"}}}),
    );
    assert_eq!(failure.id, 8);
    assert!(matches!(
        serde_json::from_str::<Message>(&encoded).unwrap(),
        Message::Response(_)
    ));
}
