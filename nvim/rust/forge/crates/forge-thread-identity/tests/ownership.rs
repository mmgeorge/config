use forge_provider_api::AgentId;
use forge_thread_identity::{ThreadOwner, ThreadOwnerError, primary_agent_id};

#[test]
fn root_and_child_owners_round_trip_without_a_binding() {
    let session = "workspace:session";
    let root = ThreadOwner::root(session);
    assert_eq!(primary_agent_id(session), "workspace:session:agent:primary");
    assert_eq!(root.agent_id().as_str(), primary_agent_id(session));
    assert!(root.is_root());
    assert_eq!(
        ThreadOwner::from_thread_id(&root.thread_id()).unwrap(),
        root
    );
    let child = ThreadOwner::new(session.into(), AgentId::new("child").unwrap()).unwrap();
    assert!(!child.is_root());
    assert_eq!(
        ThreadOwner::from_thread_id(&child.thread_id()).unwrap(),
        child
    );
    assert_eq!(child.runtime_key(), r#"["workspace:session","child"]"#);
    assert!(matches!(
        ThreadOwner::resolve(&Some(child), "another-session"),
        Err(ThreadOwnerError::SessionMismatch)
    ));
}

#[test]
fn foreign_thread_conversion_keeps_its_typed_identity_cause() {
    let thread = forge_provider_api::ThreadId::new("thread:invalid-json").unwrap();
    let failure = ThreadOwner::from_thread_id(&thread).unwrap_err();
    let provider_error: forge_provider_api::ProviderError = failure.into();
    assert!(
        std::error::Error::source(&provider_error)
            .is_some_and(|source| source.downcast_ref::<ThreadOwnerError>().is_some())
    );
    assert_eq!(
        provider_error.primary_failure().unwrap().kind(),
        forge_provider_api::ProviderFailureKind::Protocol
    );
}
