use forge_protocol::message::{Message, Response};

#[test]
fn decode_raw_outcomes_and_events_by_owner() {
    let decode = serde_json::from_str::<Message>;
    let Message::Response(response) = decode(r#"{"result":null,"id":4}"#).unwrap() else {
        panic!("expected response");
    };
    assert_eq!(response.decode_result::<()>().unwrap(), Some(()));
    let Message::Event(event) =
        decode(r#"{"payload":[5],"event":"tick","session_id":"bay"}"#).unwrap()
    else {
        panic!("expected session event");
    };
    assert_eq!(event.decode_payload::<Vec<u8>>().unwrap(), [5]);
    assert!(decode(r#"{"request_id":3,"document":"bay","event":"tick","payload":null}"#).is_err());
    assert!(decode(r#"{"id":4,"result":null,"error":{"code":"x","message":"busy"}}"#).is_err());
}

#[test]
fn replay_retargets_successes_and_conflicts_without_changing_the_original() {
    let success = Response::success(7, ()).unwrap();
    let replay = success.for_request(9);
    assert_eq!(replay.id, 9);
    assert_eq!(replay.decode_result::<()>().unwrap(), Some(()));
    assert_eq!(success.id, 7);

    #[derive(Debug, PartialEq, serde::Serialize, serde::Deserialize)]
    struct Lease<'a> {
        owner: &'a str,
    }
    let data = Lease { owner: "a" };
    let failure = Response::failure_with_details(8, "conflict", "lease held", &data).unwrap();
    let replay = failure.for_request(10);
    assert_eq!(replay.id, 10);
    let error = replay.error().unwrap();
    assert_eq!(error.code, "conflict");
    assert_eq!(error.details::<Lease>().unwrap(), Some(data));
    assert_eq!(failure.id, 8);
}
