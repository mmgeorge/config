use {
  forge_provider_api::{AgentId, ThreadId, identity::primary_agent_id},
  forge_thread_identity::{ThreadIdentity, ThreadIdentityError},
};

#[test]
fn root_and_child_threads_round_trip_without_a_binding() {
  let session = "workspace:session";
  let root = ThreadIdentity::root(session);
  assert_eq!(primary_agent_id(session), "workspace:session:agent:primary");
  assert_eq!(root.agent_id().as_str(), primary_agent_id(session));
  assert!(root.is_root());
  assert_eq!(ThreadId::root(session).unwrap(), root.thread_id());
  assert!(ThreadId::root("  ").is_err());
  assert_eq!(ThreadIdentity::from_thread_id(&root.thread_id()).unwrap(), root);
  let child = ThreadIdentity::new(session.into(), AgentId::new("child").unwrap()).unwrap();
  assert!(!child.is_root());
  assert_eq!(ThreadIdentity::from_thread_id(&child.thread_id()).unwrap(), child);
  assert_eq!(child.runtime_key(), r#"["workspace:session","child"]"#);
  assert!(matches!(ThreadIdentity::try_root("  "), Err(ThreadIdentityError::EmptySession)));
}

#[test]
fn foreign_thread_conversion_keeps_its_typed_identity_cause() {
  let thread = forge_provider_api::ThreadId::new("thread:invalid-json").unwrap();
  let failure = ThreadIdentity::from_thread_id(&thread).unwrap_err();
  let provider_error: forge_provider_api::ProviderError = failure.into();
  assert!(
    std::error::Error::source(&provider_error)
      .is_some_and(|source| source.downcast_ref::<ThreadIdentityError>().is_some())
  );
  assert_eq!(
    provider_error.primary_failure().unwrap().kind(),
    forge_provider_api::ProviderErrorKind::Protocol
  );
}
