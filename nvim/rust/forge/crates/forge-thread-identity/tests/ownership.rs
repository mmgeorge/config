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
    assert_eq!(
        ThreadOwner::resolve(&Some(child), "another-session"),
        Err(ThreadOwnerError::SessionMismatch)
    );
}
