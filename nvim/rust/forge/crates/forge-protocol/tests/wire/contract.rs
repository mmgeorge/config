use forge_protocol::contract::validate;
use serde::Serialize;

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

    let unknown = ProviderEvent {
        kind: "unregistered",
    };
    assert!(validate("session", "unregistered", &unknown).is_err());
    assert!(validate("session", "provider_event", &unknown).is_err());
    let change = DocumentChange {
        session_id: "session",
        revision: -1,
    };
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
        validate("provider", "prompt_submission", valid).unwrap();
        assert!(validate("provider", "prompt_submission", invalid).is_err());
    }
}
