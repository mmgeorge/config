//! Observe document revisions at deterministic provider boundaries.
use super::settled;
use anyhow::{Context, Result};
use forge_buffer::{
    identity::{DocumentId, ViewId},
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_harness::buffer::session::PresentationRequest;
use forge_provider_api::{TestMessageContent, Todo, TodoStatus, testing::TestPromptStep};
use forge_test::provider::step::barrier;
use serde_json::json;

#[tokio::test]
async fn streamed_reply_keeps_one_row_and_live_todos_stay_out_of_history() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let service = test.client.service.clone();
    let sink = test.client.sink.clone();
    let document = DocumentId("streamed".into());
    let session = test.session.clone();
    let call = |request| service.document(Some(session.clone()), request, &sink);
    let open = || PresentationRequest::Open {
        document: document.clone(),
        view: ViewId("stream".into()),
        width: WidthProfile {
            columns: 40,
            ..Default::default()
        },
    };
    let snapshot = || async {
        let value = call(PresentationRequest::Snapshot {
            document: document.clone(),
        })
        .await?;
        Ok::<BufferSnapshot, anyhow::Error>(serde_json::from_value(value)?)
    };
    call(open()).await?;
    let prompt = "Explain the changes to this small module with a deliberately wrapped prompt";
    let progress = |status| TestPromptStep::Todos {
        todos: vec![Todo {
            text: "Check parser".into(),
            status,
        }],
    };
    test.provider()
        .turn([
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
        ])
        .await?;
    test.client.submit(&test.session, "wrapped", prompt).await?;
    let mut first = None;
    for (id, expected, progress) in [
        ("started", "A short", "○ Check parser"),
        ("appended", "A short answer", "✓ Check parser"),
    ] {
        test.client.wait(&test.session, id).await?;
        let current = loop {
            let frame = snapshot().await?;
            let sync = call(PresentationRequest::Sync {
                document: document.clone(),
                revision: frame.revision,
            })
            .await?;
            if text(&frame).contains(expected) && sync["status"].to_string().contains(progress) {
                break frame;
            }
            tokio::task::yield_now().await;
        };
        assert!(!text(&current).contains("Check parser"));
        let block = current
            .block
            .iter()
            .find(|block| block.text.rows().any(|row| row.contains(expected)))
            .context("missing prose")?;
        if let Some((revision, ref original)) = first {
            assert_eq!(&block.id, original);
            let sync = call(PresentationRequest::Sync {
                document: document.clone(),
                revision,
            })
            .await?;
            assert!(sync["snapshot"].is_null(), "{sync}");
            let patch = sync["patch"].to_string();
            assert!(
                patch.contains("answer") && !patch.contains("Explain the changes"),
                "{patch}"
            );
            call(PresentationRequest::Close {
                document: document.clone(),
            })
            .await?;
            let reopened = call(open()).await?;
            assert!(
                reopened["status"].to_string().contains(progress),
                "{reopened}"
            );
        } else {
            first = Some((current.revision, block.id.clone()));
        }
        test.client.release(&test.session, id).await?;
    }
    settled(&test.store, &test.session, 1).await?;
    let reply = snapshot().await?;
    assert_eq!(text(&reply).matches("A short answer").count(), 1);
    assert!(!text(&reply).contains("Check parser"));
    let final_row = reply
        .block
        .iter()
        .find(|block| block.text.rows().any(|row| row.contains("A short answer")))
        .context("missing final reply")?;
    assert!(
        final_row
            .metadata
            .node
            .as_ref()
            .is_none_or(|node| node.parent.is_none())
    );
    test.shutdown().await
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
    let open = |name: &str, revision| PresentationRequest::PlanOpen {
        document: DocumentId(name.into()),
        view: ViewId("review".into()),
        plan_id: plan.id.clone(),
        digest: plan.review_digest.clone().unwrap(),
        revision,
        width: Default::default(),
        expanded_files: Default::default(),
        focused_annotation: None,
        saved_source_digest: None,
    };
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
    test.client
        .submit(&test.session, "suggestion", "```lua a.lua#L1-L1\none\n```")
        .await?;
    settled(&test.store, &test.session, 1).await?;
    let document = DocumentId("suggestion".into());
    let view = ViewId("suggestion-view".into());
    let width = WidthProfile::default();
    let call = |request| {
        test.client
            .service
            .document(Some(test.session.clone()), request, &test.client.sink)
    };
    call(PresentationRequest::Open {
        document: document.clone(),
        view: view.clone(),
        width: width.clone(),
    })
    .await?;
    for sequence in 1..=3 {
        let frame: BufferSnapshot = serde_json::from_value(
            call(PresentationRequest::Snapshot {
                document: document.clone(),
            })
            .await?,
        )?;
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
        call(serde_json::from_value(json!({
            "operation":"node", "document":document, "view":view, "sequence":sequence,
            "node":section.id.0, "generation":block.metadata.node.as_ref().unwrap().generation,
            "action":"load_more", "rows":40, "width":width
        }))?)
        .await?;
        let sync = call(PresentationRequest::Sync {
            document: document.clone(),
            revision: frame.revision,
        })
        .await?;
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
            PresentationRequest::PlanOpen {
                document: document.clone(),
                view: view.clone(),
                plan_id: plan.id,
                digest: plan.review_digest.context("missing review digest")?,
                revision: None,
                width: Default::default(),
                expanded_files: Default::default(),
                focused_annotation: None,
                saved_source_digest: None,
            },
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

fn text(snapshot: &BufferSnapshot) -> String {
    snapshot
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n")
}
