use super::*;
use forge_buffer::patch::BufferSnapshot;
use forge_provider_api::{
    ProviderFailureKind,
    testing::{TestMessageContent, TestPromptStep, TestPromptTerminal},
};
use forge_test::provider::step;

#[tokio::test]
async fn provider_failure_is_shown_once_and_does_not_leak_into_the_next_answer() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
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
    assert_eq!(
        test.chat("First question").await?.state(),
        ExchangeState::Failed
    );
    let live = test.client.transcript(&test.session).await?;
    assert_eq!(live.matches(message).count(), 1, "{live}");
    test.provider().respond("Second answer.").await?;
    assert_eq!(
        test.chat("Second question").await?.state(),
        ExchangeState::Complete
    );
    let text = test.client.transcript(&test.session).await?;
    assert!(text.contains("Second answer."), "{text}");
    assert_eq!(text.matches(message).count(), 1, "{text}");
    test.shutdown().await
}

fn fenced_response() -> [TestPromptStep; 8] {
    [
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
    ]
}

type TranscriptSync = forge_harness::session::presentation::session::PresentationSync<
    forge_buffer::patch::BufferPatch,
>;

async fn sync_transcript(
    test: &SessionFixture,
    snapshot: &BufferSnapshot,
) -> Result<TranscriptSync> {
    let reply = Box::pin(test.client.service.document(
        Some(test.session.clone()),
        PresentationRequest::Sync {
            document: snapshot.document.clone(),
            revision: snapshot.revision,
        },
    ))
    .await?;
    reply.into_sync()
}

fn code_block(snapshot: &BufferSnapshot) -> Option<&forge_buffer::block::BufferBlock> {
    snapshot
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains("fn sta")))
}

#[tokio::test]
async fn streaming_prose_preserves_completed_fence() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let document = open_transcript(&test).await?;
    test.provider().turn(fenced_response()).await?;
    test.submit("Show code").await?;
    test.client.wait(&test.session, "incomplete").await?;
    let pending = matching(&test, &document, "fn sta").await?;
    let partial = code_block(&pending).context("missing partial fence")?;
    assert!(partial.metadata.visible_decoration.is_empty());
    assert!(!partial.text.rows().any(|row| row.contains("Intro")));
    test.client.release(&test.session, "incomplete").await?;
    test.client.wait(&test.session, "code").await?;
    let initial = matching(&test, &document, "More").await?;
    let sync = sync_transcript(&test, &initial).await?;
    assert!(!sync.syntax_pending);
    let before = loop {
        let snapshot = matching(&test, &document, "fn stable").await?;
        if code_block(&snapshot).is_some_and(|block| !block.metadata.visible_decoration.is_empty())
        {
            break snapshot;
        }
        tokio::task::yield_now().await;
    };
    let fence = code_block(&before).context("missing highlighted fence")?;
    assert_eq!(partial.id, fence.id);
    test.client.release(&test.session, "code").await?;
    test.client.wait(&test.session, "prose").await?;
    let after = matching(&test, &document, "More prose").await?;
    let current = code_block(&after).context("lost fence")?;
    assert_eq!(current.id, fence.id);
    assert_eq!(
        current.metadata.visible_decoration,
        fence.metadata.visible_decoration
    );
    assert_eq!(current.text, fence.text);
    let sync = sync_transcript(&test, &before).await?;
    assert!(sync.snapshot.is_none());
    let edits = sync
        .patch
        .iter()
        .flat_map(|patch| &patch.text_edit)
        .flat_map(|edit| edit.text.rows())
        .collect::<Vec<_>>();
    assert!(edits.iter().any(|row| row.contains("prose")), "{edits:?}");
    assert!(
        !edits.iter().any(|row| row.contains("fn stable")),
        "{edits:?}"
    );
    for edit in sync.patch.iter().flat_map(|patch| &patch.metadata_edit) {
        let metadata = &edit.metadata;
        assert!(
            !metadata
                .visible_decoration
                .iter()
                .chain(&metadata.decoration)
                .chain(&metadata.source_highlight)
                .any(|decoration| decoration.capture.contains("@keyword")),
            "{edit:?}"
        );
    }
    test.client.release(&test.session, "prose").await?;
    test.shutdown().await
}

async fn matching(
    test: &SessionFixture,
    document: &DocumentId,
    text: &str,
) -> Result<BufferSnapshot> {
    loop {
        let snapshot = transcript_snapshot(test, document).await?;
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
    forge_test::checks::empty_config(&workspace)?;
    let (session, store) = client.open_with(options).await?;
    client
        .submit(&session, "earlier", "Catalog the sketches")
        .await?;
    assert!(
        settled(&store, &session, 1).await?[0]
            .checkpoint_after
            .is_some()
    );
    let first = client.hold_turn(&session).await?;
    std::fs::write(workspace.path().join("checkpoint.txt"), "after\n")?;
    let failure =
        forge_test::storage::WriteFailure::ClosingCheckpoint.install(data.path().join("data"))?;
    client.release(&session, &first).await?;
    let exchanges = settled(&store, &session, 2).await?;
    let exchange = &exchanges[1];
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert!(exchange.checkpoint_before.is_some());
    assert!(exchange.checkpoint_after.is_none());
    let diagnostic = exchange
        .finalization_error
        .as_deref()
        .context("missing checkpoint failure")?;
    assert!(
        diagnostic.contains("test refused closing checkpoint"),
        "{diagnostic}"
    );
    failure.restore()?;
    client.submit(&session, "second", "Second question").await?;
    let exchanges = settled(&store, &session, 3).await?;
    assert_eq!(exchanges[2].state(), ExchangeState::Complete);
    for exchange in &exchanges[1..] {
        let response = client
            .rpc_response(
                Some(&session),
                forge_harness::protocol::rollback::PrepareRollback::new(&exchange.id),
            )
            .await?;
        assert_eq!(
            response
                .error()
                .context("rollback unexpectedly succeeded")?
                .code,
            "rollback_missing_closing_checkpoint",
        );
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}
