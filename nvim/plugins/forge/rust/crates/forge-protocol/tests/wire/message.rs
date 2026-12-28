use forge_protocol::{message::Request, outbound};

#[test]
fn request_keeps_session_scope_outside_params() {
  let global = Request::new(3, "catalog.list", ()).unwrap();
  let mut wire = serde_json::to_value(global).unwrap();
  assert!(wire.get("session_id").is_none());
  wire["session_id"] = "greenhouse".into();
  let scoped: Request = serde_json::from_value(wire.clone()).unwrap();
  assert_eq!(scoped.session_id.as_deref(), Some("greenhouse"));
  assert_eq!(serde_json::to_value(scoped).unwrap(), wire);
}

#[test]
fn decode_raw_outcomes_and_events_by_route() {
  let decode = serde_json::from_str::<outbound::Message>;
  let outbound::Message::Response(response) = decode(r#"{"result":null,"id":4}"#).unwrap()
  else {
    panic!("expected response");
  };
  assert_eq!(response.decode_result::<()>().unwrap(), Some(()));
  let outbound::Message::SessionEvent(event) =
    decode(r#"{"payload":[5],"event":"tick","session_id":"bay"}"#).unwrap()
  else {
    panic!("expected session event");
  };
  assert_eq!(event.decode_payload::<Vec<u8>>().unwrap(), [5]);
  assert!(decode(r#"{"request_id":3,"document":"bay","event":"tick","payload":null}"#).is_err());
  assert!(decode(r#"{"id":4,"result":null,"error":{"code":"x","message":"busy"}}"#).is_err());
}
