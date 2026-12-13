use forge_protocol::message::Response;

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
