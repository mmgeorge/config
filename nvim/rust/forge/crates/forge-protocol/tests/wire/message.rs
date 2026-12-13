use forge_protocol::message::Response;

#[test]
fn replay_retargets_successes_and_conflicts_without_changing_the_original() {
    let success = Response::success(7, ()).unwrap();
    let replay = success.for_request(9);
    assert_eq!(replay.id, 9);
    assert!(replay.result().is_some_and(serde_json::Value::is_null));
    assert_eq!(success.id, 7);

    #[derive(serde::Serialize)]
    struct Lease {
        owner: &'static str,
    }
    let data = serde_json::to_value(Lease { owner: "a" }).unwrap();
    let failure = Response::failure_with_data(8, "conflict", "lease held", data.clone());
    let replay = failure.for_request(10);
    assert_eq!(replay.id, 10);
    let error = replay.error().unwrap();
    assert_eq!(error.code, "conflict");
    assert_eq!(error.data.as_ref(), Some(&data));
    assert_eq!(failure.id, 8);
}
