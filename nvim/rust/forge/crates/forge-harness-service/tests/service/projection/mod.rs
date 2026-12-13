//! Observe document revisions at deterministic provider boundaries.
mod transcript;
use anyhow::{Context, Result};
use forge_buffer::block::BufferBlock;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_harness::buffer::session::PresentationRequest;
use forge_harness::plan::PlanRecord;
use forge_provider_api::{TestMessageContent, Todo, TodoStatus, testing::TestPromptStep};
use forge_test::provider::step::barrier;
use serde_json::json;
pub(super) use transcript::{Transcript, text};

#[tokio::test]
async fn streamed_reply_keeps_one_row_and_live_todos_stay_out_of_history() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let transcript = Transcript::open(
        &test,
        WidthProfile {
            columns: 40,
            ..Default::default()
        },
    )
    .await?;
    test.provider().turn(streamed_steps()).await?;
    let prompt = test
        .submit("Explain the changes to this small module with a deliberately wrapped prompt")
        .await?;
    test.client.wait(&test.session, "started").await?;
    let first = live_reply(&transcript, "A short", "○ Check parser").await?;
    test.client.release(&test.session, "started").await?;
    test.client.wait(&test.session, "appended").await?;
    let appended = live_reply(&transcript, "A short answer", "✓ Check parser").await?;
    assert_eq!(
        prose(&first, "A short")?.id,
        prose(&appended, "A short answer")?.id
    );
    let sync = transcript.sync(first.revision).await?;
    assert!(sync["snapshot"].is_null(), "{sync}");
    let patch = sync["patch"].to_string();
    assert!(
        patch.contains("answer") && !patch.contains("Explain the changes"),
        "{patch}"
    );
    let reopened = transcript.reopen().await?;
    assert!(
        reopened["status"].to_string().contains("✓ Check parser"),
        "{reopened}"
    );
    test.client.release(&test.session, "appended").await?;
    test.settled(&prompt).await?;
    let reply = transcript.snapshot().await?;
    assert_eq!(text(&reply).matches("A short answer").count(), 1);
    assert!(!text(&reply).contains("Check parser"));
    let final_row = prose(&reply, "A short answer")?;
    assert!(
        final_row
            .metadata
            .node
            .as_ref()
            .is_none_or(|node| node.parent.is_none())
    );
    test.shutdown().await
}

fn prose<'a>(frame: &'a BufferSnapshot, expected: &str) -> Result<&'a BufferBlock> {
    frame
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains(expected)))
        .with_context(|| format!("missing prose {expected}"))
}

async fn live_reply(
    transcript: &Transcript,
    expected: &str,
    progress: &str,
) -> Result<BufferSnapshot> {
    loop {
        let frame = transcript.snapshot().await?;
        let sync = transcript.sync(frame.revision).await?;
        if text(&frame).contains(expected) && sync["status"].to_string().contains(progress) {
            assert!(!text(&frame).contains("Check parser"));
            return Ok(frame);
        }
        tokio::task::yield_now().await;
    }
}

fn streamed_steps() -> [TestPromptStep; 7] {
    let progress = |status| TestPromptStep::Todos {
        todos: vec![Todo {
            text: "Check parser".into(),
            status,
        }],
    };
    [
        progress(TodoStatus::Pending),
        TestPromptStep::UnclassifiedMessageStart {
            item: "answer".into(),
            text: "A short".into(),
        },
        barrier("started"),
        TestPromptStep::MessageDelta {
            item: "answer".into(),
            text: " answer".into(),
        },
        progress(TodoStatus::Completed),
        barrier("appended"),
        TestPromptStep::MessageCompletion {
            item: "answer".into(),
            content: TestMessageContent::Response,
        },
    ]
}

#[tokio::test]
async fn concurrent_reviews_reject_stale_comments_and_preserve_the_submitted_revision() -> Result<()>
{
    let mut test = forge_test::Test::new().await?;
    let plan = super::plan_review::submit_plan(&mut test).await?;
    let session = &test.session;

    let client = &mut test.client;
    let call = |request| {
        client
            .service
            .document(Some(session.clone()), request, &client.sink)
    };
    let open = |name, revision| review(&plan, name, revision);
    let first = call(open("original", None)).await?;
    call(open("stale", None)).await?;
    let digest = first["saved_source_digest"]
        .as_str()
        .context("missing review digest")?;
    let save = |name: &str, text: &str| -> Result<_> {
        Ok(PresentationRequest::PlanSaveAnnotations {
            document: DocumentId(name.into()),
            saved_source_digest: digest.into(),
            annotation: serde_json::from_value(json!([{
                "id":"note", "source":{"start_line":1,"end_line":1,"body":text}
            }]))?,
        })
    };
    call(save("original", "Keep the first comment")?).await?;
    let rejected = call(save("stale", "Replace it")?).await.unwrap_err();
    assert!(
        format!("{rejected:#}").contains("changed in another review"),
        "{rejected:#}"
    );
    let reopened = call(open("reopened", None)).await?;
    assert_eq!(
        reopened["annotation"][0]["source"]["body"],
        "Keep the first comment"
    );

    let path = std::path::Path::new(&plan.working_path).with_file_name("working.md");
    std::fs::write(&path, "This draft diverged from the submitted revision.")?;
    let stale = call(open("changed", None)).await.unwrap_err();
    assert!(
        format!("{stale:#}").contains("physical plan review changed"),
        "{stale:#}"
    );
    let saved = call(open("submitted", Some(1))).await?;
    assert_eq!(saved["snapshot"]["block"], first["snapshot"]["block"]);
    test.shutdown().await
}

#[tokio::test]
async fn suggestion_pages_follow_the_reply_without_reloading_the_parent() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let reply = format!(
        "Before.\n\n```suggestion 1-1\n{}```\n\nAfter.",
        "two\n".repeat(260)
    );
    test.provider().respond(reply).await?;
    test.chat("```lua a.lua#L1-L1\none\n```").await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    for sequence in 1..=3 {
        let frame = transcript.snapshot().await?;
        let block = frame
            .block
            .iter()
            .find(|block| !block.metadata.gutter.is_empty())
            .context("missing embedded suggestion")?;
        assert_eq!(block.metadata.gutter.len(), (sequence * 128).min(261));
        assert!(block.text.rows().any(|row| row.contains("After.")));
        if sequence == 3 {
            assert!(block.metadata.section.is_empty());
            break;
        }
        let section = &block.metadata.section[0];
        assert_eq!(section.revision, sequence as u64);
        let node = block
            .metadata
            .node
            .as_ref()
            .context("missing suggestion node")?;
        transcript
            .load_more(&section.id.0, node.generation, sequence as u64)
            .await?;
        let sync = transcript.sync(frame.revision).await?;
        assert!(sync["snapshot"].is_null(), "{sync}");
        assert!(
            sync["patch"]
                .as_array()
                .is_some_and(|patch| !patch.is_empty())
        );
    }
    test.shutdown().await
}

#[tokio::test]
async fn review_feedback_includes_only_each_comments_ancestors() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let plan = super::plan_review::submit_plan(&mut test).await?;
    let session = &test.session;

    let client = &mut test.client;
    let document = DocumentId("thread".into());
    let view = ViewId("review".into());
    let opened = client
        .service
        .document(
            Some(session.clone()),
            review(&plan, "thread", None),
            &client.sink,
        )
        .await?;
    let snapshot: BufferSnapshot = serde_json::from_value(opened["snapshot"].clone())?;
    let block = snapshot.block.first().context("plan review is empty")?;
    let position = forge_buffer::block::TextPosition { row: 0, column: 0 };
    let saved = |id: &str, parent: Option<&str>, body: &str| {
        json!({
            "id":id,"parent_id":parent,"source":{"start_line":1,"end_line":1,"body":body}
        })
    };
    let hold = client.hold(session).await?;
    client
        .call(
            Some(session),
            "session.active.plan.changes.request",
            json!({
                "operation_id":"follow-ups", "review":{
                    "document":document,"view":view,"sequence":1,"action":"submit",
                    "revision":snapshot.revision,"block":block.id,
                    "position":position, "target":block.target_at(position)
                },
                "draft_source_digest":opened["saved_source_digest"],
                "draft_annotation":[
                    saved("root", None, "Clarify this rounding rule."),
                    saved("follow", Some("root"), "Explain negative halves."),
                    saved("sibling", Some("root"), "Check overflow."),
                    saved("nested", Some("follow"), "Include a worked example.")
                ]
            }),
        )
        .await?;
    let sent = client.wait(session, &hold).await?;
    let prompt = sent["prompt"].as_str().context("no review feedback sent")?;
    let nested = prompt
        .split("Include a worked example.")
        .next()
        .unwrap()
        .rsplit_once("Conversation context:")
        .context("missing thread context")?
        .1;
    assert!(
        nested.contains("Clarify this rounding rule.")
            && nested.contains("Explain negative halves."),
        "{prompt}"
    );
    assert!(!nested.contains("Check overflow."), "{prompt}");
    assert_eq!(prompt.matches("Include a worked example.").count(), 1);
    test.shutdown().await
}

fn review(plan: &PlanRecord, name: &str, revision: Option<u32>) -> PresentationRequest {
    PresentationRequest::PlanOpen {
        document: DocumentId(name.into()),
        view: ViewId("review".into()),
        plan_id: plan.id.clone(),
        digest: plan.review_digest.clone().expect("missing review digest"),
        revision,
        width: Default::default(),
        expanded_files: Default::default(),
        focused_annotation: None,
        saved_source_digest: None,
    }
}
