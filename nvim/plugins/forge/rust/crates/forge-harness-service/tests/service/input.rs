//! Exercise queued input and prompt history through the service.

use forge_harness::error::{Context, Result};
use forge_harness::{
    attachment::PromptDraft,
    protocol::{
        input::{
            ApplyInput, GetInput, InputAction, InputStatus, InputIntent, InputMessage,
            InputSnapshot,
        },
        session::RecallPrompt,
    },
};
use forge_protocol::RpcRequest;
use forge_test::{SessionFixture, TestState};
use serde::Deserialize;

pub(crate) mod send;
mod steering;
mod steering_interrupt;
mod turn_transitions;

/// Match inline references to the native attachments and the saved timeline.
#[tokio::test]
async fn attachment_prompt_keeps_its_labels() -> Result<()> {
    let root = TestState::new()?;
    let providers = crate::MockProvider::default();
    let mut received = providers.record_turns("codex", "fixture-model")?;
    let host = crate::service_with(&providers);
    let mut client = crate::Client::new(&host);
    let mut options = crate::initialize(&root)?;
    options.provider.kind = forge_provider_api::ProviderId::new("codex")?;
    let (session, store) = client.open_with(options).await?;
    let file = root.path().join("notes.txt");
    let image = root.path().join("photo.png");
    std::fs::write(&file, "Notes")?;
    std::fs::write(&image, b"\x89PNG\r\n\x1a\nfixture")?;
    let text = "Check [File #1]\nagainst [Image #1]";
    let draft = PromptDraft {
        text: text.into(),
        attachments: vec![file, image],
    };
    let request = ApplyInput::submit_draft("submit-file", "file", InputIntent::Auto, draft, None)?;
    let receipt = client.rpc(Some(&session), request).await?;
    assert!(receipt.error.is_none(), "{receipt:?}");
    let exchanges = forge_test::settled(&store, &session, 1).await?;
    let turn = received.try_recv()?;
    assert_eq!(exchanges[0].prompt, text);
    assert_eq!(turn.input.label(), text);
    assert_eq!(turn.attachments.len(), 2);
    assert!(turn.attachments[0].context.contains("[File #1]"));
    assert!(turn.attachments[1].context.contains("[Image #1]"));
    host.sessions
        .shutdown(std::time::Duration::from_secs(5))
        .await
}

/// Replay the same submission after a lost response, then reject fresh operations on its removed ID.
#[tokio::test]
async fn removed_prompt_id_cannot_requeue_before_reopen() -> Result<()> {
    let mut test = held_opening(TestState::new()?).await?;
    let client = &mut test.client;
    let session = &test.session;
    let session_id = Some(session.as_str());
    let submit = |operation: &str| -> Result<ApplyInput> {
        let mut request =
            ApplyInput::submit("original-prompt", "Retain this draft", InputIntent::Queue)?;
        request.operation.id = operation.into();
        Ok(request)
    };
    let (sink, unread) = forge_protocol::outbound::channel();
    client
        .service
        .handle_request(
            Some(session.clone()),
            forge_harness::protocol::RuntimeMethod::SessionInputApply,
            submit("first-send")?.into_request(1)?,
            &sink,
        )
        .await?;
    drop(unread);
    let initial = client.rpc(session_id, GetInput {}).await?;
    let replay = client.rpc(session_id, submit("first-send")?).await?;
    let original = queued_drafts(&initial);
    let [draft] = original.as_slice() else {
        forge_harness::bail!("expected one queued draft: {initial:?}");
    };
    assert_eq!(draft.id.as_str(), "original-prompt");
    let repeated = replay.snapshot.context("missing replay snapshot")?;
    let repeated = queued_drafts(&repeated);
    let [replayed] = repeated.as_slice() else {
        forge_harness::bail!("replaying the submission changed the number of queued drafts");
    };
    assert_eq!(replayed.id, draft.id);
    assert_eq!(replayed.revision, draft.revision);
    assert_eq!(replayed.text, draft.text);
    assert_eq!(replayed.status(), draft.status());
    let remove = |operation: &str| {
        ApplyInput::new(
            operation,
            InputAction::Remove {
                id: draft.id.clone(),
                revision: draft.revision,
            },
        )
    };
    let removed = client.rpc(session_id, remove("first-remove")).await?;
    assert!(queued_drafts(&removed.snapshot.context("missing removal")?).is_empty());
    for operation in [submit("repeat-send")?, remove("repeat-remove")] {
        let id = operation.operation.id.clone();
        let rejected = client.rpc(session_id, operation).await?;
        assert!(rejected.error.is_some(), "{rejected:?}");
        assert_eq!(rejected.operation_id, Some(id));
        assert!(queued_drafts(&rejected.snapshot.context("missing rejection")?).is_empty());
    }
    let latest = client
        .rpc(session_id, RecallPrompt::default())
        .await?
        .entry
        .context("missing latest draft")?;
    let older = client
        .rpc(
            session_id,
            RecallPrompt {
                before: Some(latest.cursor),
            },
        )
        .await?
        .entry
        .context("missing older draft")?;
    assert_eq!(latest.draft.text, "Retain this draft");
    assert_eq!(older.draft.text, "Hold the opening turn");
    test.shutdown().await
}

/// Combine nested and direct settings without turning an omitted window into a reset.
#[tokio::test]
async fn queued_prompt_preserves_context_window_intent() -> Result<()> {
    use forge_harness::protocol::input::{InputChoice, InputConfig, SubmitPrompt};
    let mut test = held_opening(TestState::new()?).await?;
    let session = Some(test.session.as_str());
    for (id, window) in [
        ("keep", InputChoice::Omitted),
        ("reset", InputChoice::Clear),
    ] {
        let mut request = SubmitPrompt::identified(id, "Queue this prompt")?;
        request.queued = true;
        request.context_window = window.clone();
        request.config = Some(InputConfig {
            model: InputChoice::Set("mock".into()),
            ..InputConfig::default()
        });
        let receipt = test.client.rpc(session, request).await?;
        let queue = test.client.rpc(session, GetInput {}).await?;
        let draft = queue
            .messages
            .iter()
            .find(|message| message.id.as_str() == receipt.input_id.as_str())
            .context("missing queued input")?;
        let config = draft.config.as_ref().context("missing queued settings")?;
        assert_eq!(config.model, InputChoice::Set("mock".into()));
        assert_eq!(config.context_window, window);
    }
    test.shutdown().await
}

/// Recall draft attachments without requiring the original files after reopening.
#[tokio::test]
async fn reopening_recalls_drafts_without_replaying_the_queue() -> Result<()> {
    let root = TestState::new()?;
    let source = root.path().join("資料.txt");
    std::fs::write(&source, "retained notes")?;
    let session = {
        let mut test = held_opening(root.clone()).await?;
        let session = test.session.clone();
        let client = &mut test.client;
        let submit = |id: &str, attachments| {
            let draft = PromptDraft {
                text: format!("draft {id}"),
                attachments,
            };
            ApplyInput::submit_draft(&format!("submit-{id}"), id, InputIntent::Queue, draft, None)
        };
        let first = submit(
            "first",
            vec![root.path().join("missing.txt"), source.clone()],
        )?;
        let receipt = client.rpc(Some(&session), first).await?;
        assert!(receipt.error.is_none(), "{receipt:?}");
        #[derive(Deserialize)]
        struct Diagnostic {
            text: String,
            data: Option<Details>,
        }
        #[derive(Deserialize)]
        struct Details {
            severity: Option<String>,
        }
        let warning = client
            .wait_for_event::<Diagnostic>(|name, notice| {
                name == "provider_event" && notice.text.contains("missing.txt not attached:")
            })
            .await?;
        let details = warning
            .data
            .context("missing attachment diagnostic details")?;
        assert_eq!(details.severity.as_deref(), Some("warning"));
        let receipt = client
            .rpc(Some(&session), submit("second", vec![source.clone()])?)
            .await?;
        let snapshot = receipt.snapshot.context("missing queued drafts")?;
        let drafts = queued_drafts(&snapshot);
        assert_eq!(drafts.len(), 2);
        for (draft, id) in drafts.iter().zip(["first", "second"]) {
            assert_eq!(draft.text, format!("draft {id}"));
            assert_eq!(draft.attachments, std::slice::from_ref(&source));
        }
        test.shutdown().await?;
        session
    };
    std::fs::remove_file(&source)?;
    let mut test = SessionFixture::builder()
        .state(root)
        .resume(session)
        .open()
        .await?;
    let client = &mut test.client;
    let session_id = Some(test.session.as_str());
    let queue = client.rpc(session_id, GetInput {}).await?;
    assert!(queue.messages.is_empty());
    let mut before = None;
    for id in ["second", "first"] {
        let entry = client
            .rpc(session_id, RecallPrompt { before })
            .await?
            .entry
            .context("missing historical draft")?;
        assert_eq!(entry.draft.text, format!("draft {id}"));
        assert_eq!(entry.draft.attachments, std::slice::from_ref(&source));
        before = Some(entry.cursor);
    }
    test.shutdown().await
}

/// A failed entry remains available for explicit retry while a new prompt starts.
#[tokio::test]
async fn prompt_after_a_failed_exchange_runs_and_leaves_the_failure_to_retry() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let session = test.session.as_str();
    let client = &mut test.client;
    client
        .provider(session)
        .outcome(
            [],
            forge_provider_api::testing::TestPromptTerminal::RejectedBeforeDispatch(
                forge_provider_api::ProviderErrorKind::Runtime,
            ),
        )
        .await?;
    client
        .submit(session, "failed-prompt", "Prompt whose exchange fails")
        .await?;
    let failed_entry = |queue: &InputSnapshot| {
        queue.messages.iter().any(|message| {
            message.id.as_str() == "failed-prompt" && message.status() == InputStatus::Failed
        })
    };
    loop {
        let queue = client.rpc(Some(session), GetInput {}).await?;
        if failed_entry(&queue) {
            assert!(queue.suspended);
            break;
        }
        tokio::task::yield_now().await;
    }
    let next = test.chat("Prompt after the failure").await?;
    let queue = test.client.rpc(Some(&test.session), GetInput {}).await?;
    assert_eq!(
        next.state(),
        forge_harness::session::ExchangeState::Complete,
        "{queue:?}"
    );
    assert!(failed_entry(&queue), "{queue:?}");
    test.shutdown().await
}

/// Ignore the held opening turn, which can still be visible while it is being sent.
fn queued_drafts(snapshot: &InputSnapshot) -> Vec<&InputMessage> {
    snapshot
        .messages
        .iter()
        .filter(|draft| draft.id.as_str() != "opening")
        .collect()
}

/// Hold the prompt at the mock provider so the queue stays available until shutdown.
async fn held_opening(state: TestState) -> Result<SessionFixture> {
    let mut test = SessionFixture::builder().state(state).open().await?;
    let hold = test.client.hold(&test.session).await?;
    test.client
        .submit(&test.session, "opening", "Hold the opening turn")
        .await?;
    test.client.wait(&test.session, &hold).await?;
    Ok(test)
}
