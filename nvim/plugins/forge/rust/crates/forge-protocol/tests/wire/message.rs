use forge_protocol::message::OutboundMessage;

#[test]
fn decode_raw_outcomes_and_events_by_route() {
  let decode = serde_json::from_str::<OutboundMessage>;
  let OutboundMessage::Response(response) = decode(r#"{"result":null,"id":4}"#).unwrap()
  else {
    panic!("expected response");
  };
  assert_eq!(response.decode_result::<()>().unwrap(), Some(()));
  let OutboundMessage::Event(event) =
    decode(r#"{"payload":[5],"event":"tick","session_id":"bay"}"#).unwrap()
  else {
    panic!("expected session event");
  };
  assert_eq!(event.decode_payload::<Vec<u8>>().unwrap(), [5]);
  assert!(decode(r#"{"request_id":3,"document":"bay","event":"tick","payload":null}"#).is_err());
  assert!(decode(r#"{"id":4,"result":null,"error":{"code":"x","message":"busy"}}"#).is_err());
}
