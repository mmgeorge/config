use super::*;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_harness::buffer::session::PresentationRequest;
use forge_provider_api::{
    ProviderFailureKind,
    testing::{TestMessageContent, TestPromptStep, TestPromptTerminal},
};
use forge_test::provider::step;

#[tokio::test]
async fn provider_failure_is_shown_once_and_does_not_leak_into_the_next_answer() -> Result<()> {
    let mut test = Test::new().await?;
    let message = "The amber ledger declined revision Ω42.";
    test.provider()
        .outcome(
            [],
            TestPromptTerminal::FailedWithMessage {
                kind: ProviderFailureKind::Unknown,
                message: message.into(),
            },
        )
        .await?;
    let first = test.submit("First question").await?;
    assert_eq!(test.settled(&first).await?.state(), ExchangeState::Failed);
    let live = test.client.transcript(&test.session).await?;
    assert_eq!(live.matches(message).count(), 1, "{live}");
    test.provider().respond("Second answer.").await?;
    let second = test.submit("Second question").await?;
    assert_eq!(
        test.settled(&second).await?.state(),
        ExchangeState::Complete
    );
    let text = test.client.transcript(&test.session).await?;
    assert!(text.contains("Second answer."), "{text}");
    assert_eq!(text.matches(message).count(), 1, "{text}");
    test.shutdown().await
}

#[tokio::test]
async fn streaming_prose_preserves_completed_fence() -> Result<()> {
    let mut test = Test::new().await?;
    let document = DocumentId("streaming".into());
    test.client
        .service
        .document(
            Some(test.session.clone()),
            PresentationRequest::Open {
                document: document.clone(),
                view: ViewId("stream".into()),
                width: WidthProfile::default(),
            },
            &test.client.sink,
        )
        .await?;
    let steps = [
        TestPromptStep::UnclassifiedMessageStart {
            item: "answer".into(),
            text: "Intro\n\n```rust\nfn sta".into(),
        },
        step::barrier("incomplete"),
        TestPromptStep::MessageDelta {
            item: "answer".into(),
            text: "ble() {}".into(),
        },
        TestPromptStep::MessageDelta {
            item: "answer".into(),
            text: "\n```\n\nMore".into(),
        },
        step::barrier("code"),
        TestPromptStep::MessageDelta {
            item: "answer".into(),
            text: " prose".into(),
        },
        step::barrier("prose"),
        TestPromptStep::MessageCompletion {
            item: "answer".into(),
            content: TestMessageContent::Response,
        },
    ];
    test.provider().turn(steps).await?;
    test.client
        .submit(&test.session, "fence-input", "Show code")
        .await?;
    test.client.wait(&test.session, "incomplete").await?;
    let pending = matching(&test.client, &test.session, &document, "fn sta").await?;
    let partial = pending
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains("fn sta")))
        .context("missing partial fence")?;
    assert!(partial.metadata.visible_decoration.is_empty());
    assert!(!partial.text.rows().any(|row| row.contains("Intro")));
    test.client.release(&test.session, "incomplete").await?;
    test.client.wait(&test.session, "code").await?;
    let initial = matching(&test.client, &test.session, &document, "More").await?;
    let sync = Box::pin(test.client.service.document(
        Some(test.session.clone()),
        PresentationRequest::Sync {
            document: document.clone(),
            revision: initial.revision,
        },
        &test.client.sink,
    ))
    .await?;
    assert_eq!(sync["syntax_pending"], false);
    let before = loop {
        let snapshot = matching(&test.client, &test.session, &document, "fn stable").await?;
        if snapshot.block.iter().any(|block| {
            block.text.rows().any(|row| row.contains("fn stable"))
                && !block.metadata.visible_decoration.is_empty()
        }) {
            break snapshot;
        }
        tokio::task::yield_now().await;
    };
    let fence = before
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains("fn stable")))
        .context("missing fence")?;
    assert!(!fence.metadata.visible_decoration.is_empty());
    assert_eq!(partial.id, fence.id);
    test.client.release(&test.session, "code").await?;
    test.client.wait(&test.session, "prose").await?;
    let after = matching(&test.client, &test.session, &document, "More prose").await?;
    let current = after
        .block
        .iter()
        .find(|block| block.id == fence.id)
        .context("lost fence")?;
    assert_eq!(
        current.metadata.visible_decoration,
        fence.metadata.visible_decoration
    );
    assert_eq!(current.text, fence.text);
    let sync = Box::pin(test.client.service.document(
        Some(test.session.clone()),
        PresentationRequest::Sync {
            document: document.clone(),
            revision: before.revision,
        },
        &test.client.sink,
    ))
    .await?;
    assert!(sync["snapshot"].is_null());
    let patch = sync["patch"].to_string();
    assert!(patch.contains("prose"), "{patch}");
    assert!(
        !patch.contains("fn stable") && !patch.contains("@keyword"),
        "{patch}"
    );
    test.client.release(&test.session, "prose").await?;
    test.shutdown().await
}

async fn matching(
    client: &Client,
    session: &str,
    document: &DocumentId,
    text: &str,
) -> Result<BufferSnapshot> {
    loop {
        let snapshot: BufferSnapshot = serde_json::from_value(
            client
                .service
                .document(
                    Some(session.to_owned()),
                    PresentationRequest::Snapshot {
                        document: document.clone(),
                    },
                    &client.sink,
                )
                .await?,
        )?;
        if snapshot
            .block
            .iter()
            .any(|block| block.text.rows().any(|row| row.contains(text)))
        {
            return Ok(snapshot);
        }
        tokio::task::yield_now().await;
    }
}

#[tokio::test]
async fn a_failed_closing_checkpoint_preserves_the_reply_and_allows_new_input() -> Result<()> {
    let workspace = forge_test_support::git_repository();
    let data = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let mut options = initialize(&data)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    std::fs::write(workspace.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let (session, store) = client.open_with(options).await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "inject a failure only on the closing checkpoint update"
    )]
    let database =
        forge_harness_storage::database::HistoryConnection::open(&data.path().join("data"))?;
    let first = client.hold_turn(&session).await?;
    std::fs::write(workspace.path().join("checkpoint.txt"), "after\n")?;
    database.execute_batch(
        "CREATE TRIGGER reject_closing_checkpoint BEFORE UPDATE OF closing_checkpoint_id ON exchange
         WHEN NEW.closing_checkpoint_id IS NOT NULL
         BEGIN SELECT RAISE(ABORT, 'test refused closing checkpoint'); END;"
    )?;
    client.release(&session, &first).await?;
    assert_eq!(
        settled(&store, &session, 1).await?[0].state(),
        ExchangeState::Complete
    );
    let (baseline,after,diagnostic):(bool,Option<String>,String) = database.query_row(
        "SELECT baseline_checkpoint_id IS NOT NULL,closing_checkpoint_id,close_diagnostic FROM exchange WHERE session_id=?1",
        [&session],|row|Ok((row.get(0)?,row.get(1)?,row.get(2)?)))?;
    assert!(baseline && after.is_none());
    assert!(
        diagnostic.contains("test refused closing checkpoint"),
        "{diagnostic}"
    );
    database.execute_batch("DROP TRIGGER reject_closing_checkpoint")?;
    client.submit(&session, "second", "Second question").await?;
    assert_eq!(
        settled(&store, &session, 2).await?[1].state(),
        ExchangeState::Complete
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}
