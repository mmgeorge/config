use super::*;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_harness::buffer::session::PresentationRequest;
use forge_provider_api::testing::{TestHoldId, TestMessageContent, TestPromptStep};

#[tokio::test]
async fn provider_failure_is_shown_once_and_does_not_leak_into_the_next_answer() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    let message = "The amber ledger declined revision Ω42.";
    client
        .script(
            &session,
            json!([]),
            json!({"failed_with_message":{"kind":"unknown","message":message}}),
        )
        .await?;
    client.submit(&session, "first", "First question").await?;
    assert_eq!(
        settled(&store, &session, 1).await?[0].state(),
        ExchangeState::Failed
    );
    let live = client.transcript(&session).await?;
    assert_eq!(live.matches(message).count(), 1, "{live}");
    client
        .script(
            &session,
            json!([{"kind":"message","content":"response","text":"Second answer."}]),
            json!("completed"),
        )
        .await?;
    client.submit(&session, "second", "Second question").await?;
    let history = settled(&store, &session, 2).await?;
    assert_eq!(history[1].state(), ExchangeState::Complete);
    let text = client.transcript(&session).await?;
    assert!(text.contains("Second answer."), "{text}");
    assert_eq!(text.matches(message).count(), 1, "{text}");
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn streaming_prose_preserves_completed_fence() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, _) = client.open_session(&root).await?;
    let document = DocumentId("streaming".into());
    host.document(
        Some(session.clone()),
        PresentationRequest::Open {
            document: document.clone(),
            view: ViewId("stream".into()),
            width: WidthProfile::default(),
        },
        &client.sink,
    )
    .await?;
    let incomplete = TestHoldId::new("incomplete")?;
    let code = TestHoldId::new("code")?;
    let prose = TestHoldId::new("prose")?;
    let steps = vec![
        TestPromptStep::UnclassifiedMessageStart {
            item: "answer".into(),
            text: "Intro\n\n```rust\nfn sta".into(),
        },
        TestPromptStep::Barrier { id: incomplete },
        TestPromptStep::MessageDelta {
            item: "answer".into(),
            text: "ble() {}".into(),
        },
        TestPromptStep::MessageDelta {
            item: "answer".into(),
            text: "\n```\n\nMore".into(),
        },
        TestPromptStep::Barrier { id: code },
        TestPromptStep::MessageDelta {
            item: "answer".into(),
            text: " prose".into(),
        },
        TestPromptStep::Barrier { id: prose },
        TestPromptStep::MessageCompletion {
            item: "answer".into(),
            content: TestMessageContent::Response,
        },
    ];
    client
        .script(&session, serde_json::to_value(steps)?, json!("completed"))
        .await?;
    client.submit(&session, "fence-input", "Show code").await?;
    client.wait(&session, "incomplete").await?;
    let pending = matching(&client, &session, &document, "fn sta").await?;
    let partial = pending
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains("fn sta")))
        .context("missing partial fence")?;
    assert!(partial.metadata.visible_decoration.is_empty());
    assert!(!partial.text.rows().any(|row| row.contains("Intro")));
    client.release(&session, "incomplete").await?;
    client.wait(&session, "code").await?;
    let initial = matching(&client, &session, &document, "More").await?;
    let sync = Box::pin(host.document(
        Some(session.clone()),
        PresentationRequest::Sync {
            document: document.clone(),
            revision: initial.revision,
        },
        &client.sink,
    ))
    .await?;
    assert_eq!(sync["syntax_pending"], false);
    let before = loop {
        let snapshot = matching(&client, &session, &document, "fn stable").await?;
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
    client.release(&session, "code").await?;
    client.wait(&session, "prose").await?;
    let after = matching(&client, &session, &document, "More prose").await?;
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
    let sync = Box::pin(host.document(
        Some(session.clone()),
        PresentationRequest::Sync {
            document: document.clone(),
            revision: before.revision,
        },
        &client.sink,
    ))
    .await?;
    assert!(sync["snapshot"].is_null());
    let patch = sync["patch"].to_string();
    assert!(patch.contains("prose"), "{patch}");
    assert!(
        !patch.contains("fn stable") && !patch.contains("@keyword"),
        "{patch}"
    );
    client.release(&session, "prose").await?;
    host.sessions.shutdown(Duration::from_secs(5)).await
}

async fn matching(
    client: &Client<'_>,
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
    client
        .release(&session, first["id"].as_str().unwrap())
        .await?;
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
