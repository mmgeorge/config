use forge_protocol::{contract::SessionEventName, message::SessionEvent};
use serde::Serialize;

fn encode(event: SessionEventName, payload: impl Serialize) -> serde_json::Result<SessionEvent> {
    SessionEvent::new("session".into(), event, payload)
}

#[test]
fn unknown_provider_events_and_negative_document_revisions_are_rejected() {
    #[derive(Serialize)]
    struct ProviderEvent {
        kind: &'static str,
    }
    #[derive(Serialize)]
    struct DocumentChange {
        session_id: &'static str,
        revision: i64,
    }

    let unknown = ProviderEvent {
        kind: "unregistered",
    };
    assert!(encode(SessionEventName::ProviderEvent, &unknown).is_err());
    let change = DocumentChange {
        session_id: "session",
        revision: -1,
    };
    assert!(encode(SessionEventName::DocumentChanged, &change).is_err());
}

#[test]
fn nested_fields_keep_their_types_when_a_nullable_sibling_is_absent() {
    #[derive(Serialize)]
    struct Event<T> {
        kind: &'static str,
        data: Runtime<T>,
    }
    #[derive(Serialize)]
    struct Runtime<T> {
        session_id: &'static str,
        provider: T,
        model: Option<&'static str>,
    }

    for model in [Some("basalt"), None] {
        let valid = Event {
            kind: "runtime_resolved",
            data: Runtime {
                session_id: "session",
                provider: "quarry",
                model,
            },
        };
        let invalid = Event {
            kind: "runtime_resolved",
            data: Runtime {
                session_id: "session",
                provider: 1,
                model,
            },
        };
        encode(SessionEventName::ProviderEvent, valid).unwrap();
        assert!(encode(SessionEventName::ProviderEvent, invalid).is_err());
    }
}
