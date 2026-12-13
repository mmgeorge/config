use forge_protocol::contract::validate;
use serde::Serialize;
use serde_json::to_value;

#[test]
fn unknown_events_and_negative_document_revisions_are_rejected() {
    #[derive(Serialize)]
    struct ProviderEvent {
        kind: &'static str,
    }
    #[derive(Serialize)]
    struct DocumentChange {
        session_id: &'static str,
        revision: i64,
    }

    let unknown = to_value(ProviderEvent {
        kind: "unregistered",
    })
    .unwrap();
    assert!(validate("session", "unregistered", &unknown).is_err());
    assert!(validate("session", "provider_event", &unknown).is_err());
    let change = to_value(DocumentChange {
        session_id: "session",
        revision: -1,
    })
    .unwrap();
    assert!(validate("session", "document_changed", &change).is_err());
}

#[test]
fn prompt_tokens_require_numbers_even_without_a_document() {
    #[derive(Serialize)]
    struct Prompt<T> {
        data: Submission<T>,
    }
    #[derive(Serialize)]
    struct Submission<T> {
        document: Option<&'static str>,
        token: T,
        state: &'static str,
    }

    for document in [Some("doc"), None] {
        let valid = Prompt {
            data: Submission {
                document,
                token: 1,
                state: "accepted",
            },
        };
        let invalid = Prompt {
            data: Submission {
                document,
                token: "1",
                state: "accepted",
            },
        };
        validate("provider", "prompt_submission", &to_value(valid).unwrap()).unwrap();
        assert!(validate("provider", "prompt_submission", &to_value(invalid).unwrap()).is_err());
    }
}
