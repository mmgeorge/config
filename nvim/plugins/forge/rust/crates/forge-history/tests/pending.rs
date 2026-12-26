use std::{
    path::Path,
    sync::{Arc, LazyLock},
};

use forge_exchange::input::{PromptId, ProviderInput};
use forge_history::Result;
use forge_history::backend::HistoryBackend;
use forge_history::database::HistoryConnection;
use forge_history::pending_messages::{PendingInputRegistry, PendingMessage, PendingSource};
use forge_history::writer::{HistoryWriter, WriterRegistry};
use forge_provider_api::forge::{CheckResult, CheckResultState, SessionMessage, TurnKind};
use rusqlite::Connection;

#[test]
fn acceptance_retires_only_the_addressed_live_message() -> Result<()> {
    let registry = PendingInputRegistry::default();
    let parent = Arc::default();
    registry.attach("parent", &parent);
    let child = Arc::default();
    registry.attach("child", &child);
    let prepare = |id: &str, recipient: &str| {
        PendingMessage::prepare(
            id.into(),
            recipient.into(),
            &ProviderInput::from_user_text(id),
        )
    };
    parent.publish(prepare("z-first", "parent")?);
    parent.publish(prepare("a-second", "parent")?);
    child.publish(prepare("z-first", "child")?);
    parent.publish_view("z-first".into());
    child.publish_view("z-first".into());
    assert_eq!(
        parent
            .snapshot()
            .iter()
            .map(|entry| entry.id.as_str())
            .collect::<Vec<_>>(),
        ["z-first", "a-second"]
    );
    parent.remove_with_view("z-first");
    assert_eq!(parent.snapshot()[0].id, "a-second");
    assert_eq!(child.snapshot()[0].id, "z-first");
    assert_eq!(
        registry.view_inputs(),
        [("child".to_owned(), "z-first".to_owned())]
    );
    Ok(())
}

#[test]
fn a_retired_session_cannot_confirm_its_replacement_inputs() -> Result<()> {
    let registry = PendingInputRegistry::default();
    let pending = || {
        PendingMessage::prepare(
            "reply".into(),
            "session".into(),
            &ProviderInput::from_user_text("Continue"),
        )
    };
    let previous = Arc::default();
    registry.attach("session", &previous);
    previous.publish(pending()?);
    previous.hold_for_tool_confirmation("turn", "tool", vec!["reply".into()]);
    let active = Arc::default();
    registry.attach("session", &active);
    active.publish(pending()?);
    active.hold_for_tool_confirmation("turn", "tool", vec!["reply".into()]);

    previous.confirm_tool("turn", "tool");
    assert!(active.awaits_tool_confirmation("reply"));
    assert!(active.contains("reply"));
    active.confirm_tool("turn", "tool");
    assert!(!active.awaits_tool_confirmation("reply"));
    assert!(!active.contains("reply"));
    Ok(())
}

#[test]
fn replaced_session_rejects_late_updates() -> Result<()> {
    let registry = PendingInputRegistry::default();
    let old = Arc::default();
    registry.attach("session", &old);
    let input =
        ProviderInput::from_user_text("Run the formatter").with_prompt_id(Some(PromptId::new(9)?));
    let message = || PendingMessage::prepare("format".into(), "session".into(), &input);
    old.publish(message()?);
    let reconnect = registry.get("session").unwrap();
    assert!(Arc::ptr_eq(&old, &reconnect));
    assert_eq!(reconnect.get("format").unwrap().input, input);

    let replacement = Arc::default();
    registry.attach("session", &replacement);
    assert!(old.is_empty());
    assert!(replacement.is_empty());
    replacement.publish(message()?);

    old.retire();
    old.publish(message()?);
    assert!(old.is_empty());
    assert!(Arc::ptr_eq(&replacement, &registry.get("session").unwrap()));
    assert_eq!(replacement.get("format").unwrap().input, input);
    replacement.retire();
    assert!(registry.get("session").is_none());
    Ok(())
}

/// The writer hands out leases in order, so a second one on the same thread would wait forever.
#[test]
fn a_second_lease_on_one_thread_fails_instead_of_deadlocking() -> Result<()> {
    let root = tempfile::tempdir()?;
    let writer = HistoryWriter::<FixtureBackend>::for_root(root.path())?;
    let lease = writer.lease()?;
    let error = writer
        .clone()
        .lease()
        .err()
        .expect("the second lease was granted");
    assert!(error.to_string().contains("already holds"), "{error}");
    drop(lease);
    drop(writer.lease()?);
    Ok(())
}

#[test]
fn retry_rejects_reusing_the_pending_id_with_a_different_prompt() -> Result<()> {
    let root = tempfile::tempdir()?;
    let writer = HistoryWriter::<FixtureBackend>::for_root(root.path())?;
    let pending = Arc::default();
    writer.attach_pending("session", &pending)?;
    let original = PromptId::new(9)?;
    let message = |prompt| {
        let input =
            ProviderInput::from_user_text("Check the schedule").with_prompt_id(Some(prompt));
        PendingMessage::prepare("schedule".into(), "session".into(), &input)
    };
    writer
        .lease()?
        .claim_pending(&pending, message(original)?)?;
    let first = pending.get("schedule").unwrap();

    writer
        .lease()?
        .claim_pending(&pending, message(original)?)?;
    let error = writer
        .lease()?
        .claim_pending(&pending, message(PromptId::new(10)?)?)
        .expect_err("a pending input cannot change its prompt");
    assert!(error.to_string().contains("already in use"));
    assert!(Arc::ptr_eq(&first, &pending.get("schedule").unwrap()));
    Ok(())
}

#[test]
fn retrying_a_steer_preserves_its_admission_order() -> Result<()> {
    let root = tempfile::tempdir()?;
    let writer = HistoryWriter::<FixtureBackend>::for_root(root.path())?;
    let pending = Arc::default();
    writer.attach_pending("session", &pending)?;
    let aside = ProviderInput::kind(TurnKind::SessionMessage {
        message: SessionMessage {
            from_session_id: "side".into(),
            from_session_name: "Notes".into(),
            text: "Visit the archive first".into(),
        },
    });
    let claimed = aside.with_prompt_id(Some(PromptId::new(9)?));
    let lease = writer.lease()?;
    for (id, input, exchange) in [
        (
            "z-first",
            ProviderInput::from_user_text("Review the index"),
            "35",
        ),
        ("m-aside", claimed.clone(), "17"),
        (
            "a-last",
            ProviderInput::from_user_text("Review the appendix"),
            "35",
        ),
        ("m-aside", claimed.clone(), "17"),
    ] {
        lease.claim_pending(
            &pending,
            PendingMessage::prepare_steering(id.into(), "session".into(), &input, exchange)?,
        )?;
    }
    let entries = pending.snapshot();
    let ids: Vec<_> = entries.iter().map(|entry| entry.id.as_str()).collect();
    assert_eq!(ids, ["z-first", "m-aside", "a-last"]);
    assert_eq!(entries[1].input, claimed);
    assert_eq!(
        entries[1].source,
        PendingSource::Steering {
            exchange_id: "17".into(),
        }
    );
    assert_eq!(pending.steering_ids("17"), ["m-aside"]);
    pending.remove("m-aside");
    assert!(pending.steering_ids("17").is_empty());
    let entries = pending.snapshot();
    let ids: Vec<_> = entries.iter().map(|entry| entry.id.as_str()).collect();
    assert_eq!(ids, ["z-first", "a-last"]);
    Ok(())
}

#[test]
fn removing_check_results_updates_only_their_exchange() -> Result<()> {
    let pending = Arc::default();
    PendingInputRegistry::default().attach("session", &pending);
    for (id, exchange_id) in [("parser", "17"), ("index", "35"), ("lexer", "17")] {
        let input = ProviderInput::kind(TurnKind::CheckResult {
            result: CheckResult {
                run_id: id.into(),
                exchange_id: exchange_id.into(),
                state: CheckResultState::Failed,
                checks: Vec::new(),
            },
        });
        pending.publish(PendingMessage::prepare(
            id.into(),
            "session".into(),
            &input,
        )?);
    }

    let run_ids = |exchange| {
        pending
            .check_results(exchange)
            .into_iter()
            .map(|(_, id)| id)
            .collect::<Vec<_>>()
    };
    assert_eq!(run_ids("17"), ["parser", "lexer"]);
    assert_eq!(pending.finished_check_ids("17"), ["parser", "lexer"]);
    pending.remove("lexer");
    assert_eq!(run_ids("17"), ["parser"]);
    assert_eq!(pending.finished_check_ids("17"), ["parser"]);
    pending.remove("parser");
    assert!(!pending.has_check_result("17"));
    assert_eq!(run_ids("35"), ["index"]);
    Ok(())
}
struct FixtureBackend;

impl HistoryBackend for FixtureBackend {
    type Store = HistoryConnection;

    fn registry() -> &'static WriterRegistry<Self> {
        static WRITERS: LazyLock<WriterRegistry<FixtureBackend>> = LazyLock::new(Default::default);
        &WRITERS
    }

    #[expect(
        clippy::disallowed_methods,
        reason = "the test writer owns disposable history"
    )]
    fn open(root: &Path) -> Result<Self::Store> {
        Ok(HistoryConnection::open(root)?)
    }

    #[expect(
        clippy::disallowed_methods,
        reason = "the test writer owns disposable history"
    )]
    fn read_only(root: &Path) -> Result<Self::Store> {
        Ok(HistoryConnection::read_only(root)?)
    }

    fn connection(store: &Self::Store) -> &Connection {
        store
    }
}
