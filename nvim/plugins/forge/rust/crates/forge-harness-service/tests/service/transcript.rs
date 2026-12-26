//! Observe document revisions at deterministic provider boundaries.
mod diffs;
mod view;
use crate::plan_review::{opened_review, review_response};
use forge_buffer::block::BufferBlock;
use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_harness::error::{Context, Result};
use forge_harness::plan::{PlanAnnotationInput, PlanRecord, ReviewAnnotation};
use forge_harness::session::timeline::ViewRequest;
use forge_provider_api::{TestMessageContent, Todo, TodoStatus, testing::TestPromptStep};
use forge_test::protocol::plan::RequestPlanChanges;
use forge_test::provider::step::barrier;
pub(super) use view::{Transcript, text};

/// Keep the test host's locked state files outside Git checkpoint capture.
fn transcript_repository() -> Result<tempfile::TempDir> {
    let root = forge_test_support::git_repository();
    std::fs::create_dir_all(root.path().join(".git/info"))?;
    std::fs::write(
        root.path().join(".git/info/exclude"),
        "/data/\n/.forge/checks.toml\n/.mock/\n",
    )?;
    Ok(root)
}

#[tokio::test]
async fn linked_diff_pins_commit_and_branch_comparisons() -> Result<()> {
    use forge_git::test_support::{
        set_reference, stage_and_commit, write_commit, write_index_tree,
    };
    use forge_test::prelude::*;
    let root = transcript_repository()?;
    let workspace = root.path().to_owned();
    let file = workspace.join("sample.ts");
    std::fs::write(&file, "const parent = 1\n")?;
    let parent = stage_and_commit(&workspace, &["sample.ts"], "Parent version");
    let parent_tree = write_index_tree(&workspace);
    let first = write_commit(&workspace, parent_tree, &[], "Independent root");
    std::fs::write(&file, "const alternate = 3\n")?;
    stage_and_commit(&workspace, &["sample.ts"], "Alternate version");
    let alternate_tree = write_index_tree(&workspace);
    let alternate = write_commit(&workspace, alternate_tree, &[parent], "Alternate tip");
    let base = write_commit(&workspace, alternate_tree, &[parent], "Separate branch tip");
    set_reference(&workspace, "refs/heads/review-base", base);
    std::fs::write(&file, "const new = 2\n")?;
    stage_and_commit(&workspace, &["sample.ts"], "New version");
    let head_tree = write_index_tree(&workspace);
    let head = write_commit(&workspace, head_tree, &[parent, alternate], "Merge tip");
    set_reference(&workspace, "refs/heads/review-head", head);
    let state = TestState::from(root);
    let mut test = SessionFixture::builder()
        .state(state.clone())
        .open()
        .await?;
    let transcript = Transcript::open(&test, WidthProfile::default()).await?;
    let abbreviated = &head.to_string()[..12];
    let answer = format!(
        "Commit\n\n```diff\tsample.ts@{abbreviated}\n```\n\nBranches\n\n```diff\tsample.ts@review-base..review-head#L1-L1\n```\n\nMixed\n\n```diff\tsample.ts@{parent}..review-head\n```\n\nRoot\n\n```diff\tsample.ts@{first}\n```\n\nDone"
    );
    test.provider().respond(&answer).await?;
    test.chat("Show the changed line").await?;
    let single = "-const parent = 1\n+const new = 2";
    let pair = "-const alternate = 3\n+const new = 2";
    let live = text(&transcript.highlight().await?);
    assert_eq!(live.matches(single).count(), 2, "{live}");
    assert!(live.contains(pair), "{live}");
    assert!(
        live.contains("@@ -0,0 +1,1 @@\n+const parent = 1"),
        "{live}"
    );
    let session = test.session.clone();
    test.shutdown().await?;
    std::fs::write(&file, "later\n")?;
    let later = stage_and_commit(&workspace, &["sample.ts"], "Later version");
    set_reference(&workspace, "refs/heads/review-head", later);
    let resumed = SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
    let transcript = Transcript::open(&resumed, WidthProfile::default()).await?;
    transcript
        .resize(WidthProfile {
            columns: 96,
            ..WidthProfile::default()
        })
        .await?;
    let saved = text(&transcript.highlight().await?);
    assert_eq!(saved.matches(single).count(), 2, "{saved}");
    assert!(saved.contains(pair), "{saved}");
    assert!(!saved.contains("later"));
    resumed.shutdown().await
}

#[tokio::test]
async fn signed_response_preview_survives_reopening() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let transcript = Transcript::open(&test, WidthProfile::default()).await?;
    for language in ["diff", "text"] {
        let reply = format!(
            "```{language}\nComparison\n\n  start\n-     _proxy.updateFileProvider\n+     this.reload\n  finish\n```"
        );
        test.provider().respond(&reply).await?;
        test.chat("Compare calls").await?;
    }
    for reply in [
        "Summary\n\n- first\n- second\n- third",
        "Done",
        "Finished",
        "End",
    ] {
        test.provider().respond(reply).await?;
        test.chat("Continue").await?;
    }
    let changes = ["-     _proxy.updateFileProvider", "+     this.reload"];
    for reopened in [false, true] {
        let frame = if reopened {
            transcript.reopen().await?.transcript
        } else {
            transcript.snapshot().await?
        };
        assert_eq!(
            prose(&frame, "Summary")?.text.wire_rows(),
            ["Summary", "", "• first"]
        );
        let answers: Vec<_> = frame
            .block
            .iter()
            .filter(|block| block.text.row(0) == Some(changes[0]))
            .collect();
        assert_eq!(answers.len(), 2, "{}", text(&frame));
        for (answer, (sequence, language)) in answers.iter().zip([(1, "diff"), (2, "text")]) {
            assert_eq!(answer.text.wire_rows(), changes);
            let id = &answer.metadata.node.as_ref().context("response node")?.id;
            transcript
                .expand(&frame, sequence, |node| node.id == *id)
                .await?;
            let expanded = transcript.snapshot().await?;
            let full = expanded
                .block
                .iter()
                .find(|block| block.id == answer.id)
                .context("expanded response")?;
            assert_eq!(
                full.text.wire_rows(),
                [
                    language,
                    "Comparison",
                    "",
                    "  start",
                    changes[0],
                    changes[1],
                    "  finish"
                ]
            );
        }
    }
    test.shutdown().await
}

/// Keep live commentary visible when a usage update removes a wrapped heading row.
#[tokio::test]
async fn live_heading_shrinks_while_commentary_is_visible() -> Result<()> {
    use forge_test::provider::step::{commentary, response};

    let mut test = forge_test::SessionFixture::builder().open().await?;
    let width = WidthProfile {
        columns: 30,
        ..Default::default()
    };
    let transcript = Transcript::open(&test, width).await?;
    test.provider()
        .turn([
            commentary("Editing notes"),
            input_usage("first", Some(400))?,
            barrier("wrapped"),
            input_usage("second", None)?,
            barrier("short"),
            response("Done"),
        ])
        .await?;
    let submission = test.submit("Edit notes").await?;
    test.client.wait(&test.session, "wrapped").await?;
    while !text(&transcript.snapshot().await?).contains("100%") {
        tokio::task::yield_now().await;
    }
    let before = transcript.reopen().await?.transcript;
    assert_eq!(prose(&before, "Thinking")?.text.row_count(), 2);
    test.client.release(&test.session, "wrapped").await?;
    test.client.wait(&test.session, "short").await?;
    let after = loop {
        transcript.sync(before.revision).await?;
        let frame = transcript.snapshot().await?;
        if text(&frame).contains("in 800") {
            break frame;
        }
        tokio::task::yield_now().await;
    };
    let heading = prose(&after, "Thinking")?;
    assert_eq!(heading.text.row_count(), 1);
    assert!(heading.metadata.fold.is_empty());
    assert!(text(&after).contains("Editing notes"));
    test.client.release(&test.session, "short").await?;
    test.settled(&submission).await?;
    test.shutdown().await
}

/// Omit the second cache count so the combined label drops its percentage.
fn input_usage(id: &str, cached_input: Option<u64>) -> Result<TestPromptStep> {
    use forge_provider_api::{TurnUsageReport, UsageReportId, usage::TokenUsage};

    let usage = TokenUsage {
        input: Some(400),
        cached_input,
        output: None,
        reasoning: None,
    };
    Ok(TestPromptStep::Usage {
        report: TurnUsageReport::call(UsageReportId::new(id)?, None, 30, Some(usage), None)?,
    })
}

/// A role reported for an earlier message must never pin the live output.
#[tokio::test]
async fn newest_prose_replaces_an_earlier_answer_before_classification() -> Result<()> {
    use forge_test::provider::step::{commentary, read_file, response};
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let todo_update = |label: &str| TestPromptStep::Todos {
        todos: vec![Todo {
            text: label.into(),
            status: TodoStatus::Completed,
        }],
    };
    test.provider()
        .turn([
            response("Earlier answer"),
            commentary("Checking again"),
            read_file("notes.txt"),
            todo_update("Read notes"),
            barrier("read"),
            TestPromptStep::UnclassifiedMessageStart {
                item: "next".into(),
                text: "New".into(),
            },
            TestPromptStep::MessageDelta {
                item: "next".into(),
                text: " text".into(),
            },
            todo_update("Draft arrived"),
            barrier("draft"),
            TestPromptStep::MessageSnapshot {
                item: "next".into(),
                content: TestMessageContent::Response,
            },
        ])
        .await?;
    let submission = test.submit("Review notes").await?;
    for (hold, label, expected, hidden) in [
        ("read", "Read notes", "Checking again", "Earlier answer"),
        ("draft", "Draft arrived", "New text", "Checking again"),
    ] {
        test.client.wait(&test.session, hold).await?;
        let revision = transcript.snapshot().await?.revision;
        while !transcript.status_text(revision).await?.contains(label) {
            tokio::task::yield_now().await;
        }
        let visible = text(&transcript.snapshot().await?);
        assert!(
            visible.contains(expected) && !visible.contains(hidden),
            "{visible}"
        );
        assert_eq!(visible.contains("Tools ·"), hold == "read", "{visible}");
        test.client.release(&test.session, hold).await?;
    }
    test.settled(&submission).await?;
    transcript.reopen().await?;
    let saved = text(&transcript.snapshot().await?);
    assert!(
        saved.contains("New text") && !saved.contains("Earlier answer"),
        "{saved}"
    );
    test.shutdown().await
}

#[tokio::test]
async fn streamed_reply_keeps_one_row_and_live_todos_stay_out_of_history() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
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
    test.client.discard_buffered_notifications();
    test.client.release(&test.session, "started").await?;
    test.client.wait(&test.session, "todo_updated").await?;
    // No reply text changes until the editor observes the new status.
    loop {
        test.client
            .wait_for_event::<serde::de::IgnoredAny>(|name, _| name == "document_changed")
            .await?;
        if transcript
            .status_text(first.revision)
            .await?
            .contains("✓ Check parser")
        {
            break;
        }
    }
    assert_eq!(transcript.snapshot().await?.revision, first.revision);
    test.client.release(&test.session, "todo_updated").await?;
    test.client.wait(&test.session, "appended").await?;
    let appended = live_reply(&transcript, "A short answer", "✓ Check parser").await?;
    assert_eq!(
        prose(&first, "A short")?.id,
        prose(&appended, "A short answer")?.id
    );
    let sync = transcript.sync(first.revision).await?;
    assert!(sync.snapshot.is_none());
    let patch = sync
        .patch
        .iter()
        .flat_map(|patch| &patch.text_edit)
        .flat_map(|edit| edit.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(
        patch.contains("answer") && !patch.contains("Explain the changes"),
        "{patch}"
    );
    let reopened = transcript.reopen().await?;
    assert!(text(&reopened.status).contains("✓ Check parser"));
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
        let status = transcript.status_text(frame.revision).await?;
        if text(&frame).contains(expected) && status.contains(progress) {
            assert!(!text(&frame).contains("Check parser"));
            return Ok(frame);
        }
        tokio::task::yield_now().await;
    }
}

fn streamed_steps() -> [TestPromptStep; 8] {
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
        progress(TodoStatus::Completed),
        barrier("todo_updated"),
        TestPromptStep::MessageDelta {
            item: "answer".into(),
            text: " answer".into(),
        },
        barrier("appended"),
        TestPromptStep::MessageSnapshot {
            item: "answer".into(),
            content: TestMessageContent::Response,
        },
    ]
}

#[tokio::test]
async fn concurrent_reviews_reject_stale_comments_and_preserve_the_submitted_revision() -> Result<()>
{
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let plan = super::plan_review::submit_plan(&mut test).await?;
    let session = &test.session;

    let client = &mut test.client;
    let call = |request| client.service.document(Some(session.clone()), request);
    let open = |name, revision| review(&plan, name, revision);
    let first = opened_review(review_response(call(open("original", None)).await?)?)?;
    call(open("stale", None)).await?;
    let save = |name: &str, body: &str| ViewRequest::PlanSaveAnnotations {
        document: DocumentId(name.into()),
        saved_source_digest: first.saved_source_digest().to_owned(),
        annotation: vec![comment("note", None, body)],
    };
    call(save("original", "Keep the first comment")).await?;
    let rejected = call(save("stale", "Replace it"))
        .await
        .err()
        .expect("stale review was accepted");
    assert!(
        format!("{rejected:#}").contains("changed in another review"),
        "{rejected:#}"
    );
    let reopened = opened_review(review_response(call(open("reopened", None)).await?)?)?;
    assert_eq!(reopened.annotation[0].source.body, "Keep the first comment");

    let path = std::path::Path::new(&plan.working_path).with_file_name("working.md");
    std::fs::write(&path, "This draft diverged from the submitted revision.")?;
    let stale = call(open("changed", None))
        .await
        .err()
        .expect("stale review was accepted");
    assert!(
        format!("{stale:#}").contains("physical plan review changed"),
        "{stale:#}"
    );
    let saved = opened_review(review_response(call(open("submitted", Some(1))).await?)?)?;
    assert_eq!(saved.snapshot.block, first.snapshot.block);
    test.shutdown().await
}

#[tokio::test]
async fn a_comment_can_change_only_until_a_prompt_carries_it() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let plan = super::plan_review::submit_plan(&mut test).await?;
    let opened = open_review(&test, &plan, "editing").await?;
    let digest = opened.saved_source_digest().to_owned();
    let save = |annotation| ViewRequest::PlanSaveAnnotations {
        document: DocumentId("editing".into()),
        saved_source_digest: digest.clone(),
        annotation,
    };
    let session = Some(test.session.clone());
    let root = || comment("root", None, "Round to two places.");
    let follow = || comment("follow", Some("root"), "Round halves up.");

    for body in ["Round the total.", "Round to two places."] {
        let annotation = vec![comment("root", None, body)];
        test.client
            .service
            .document(session.clone(), save(annotation))
            .await?;
    }
    test.provider().respond("The callable rounds.").await?;
    test.chat("Explain the callable.").await?;

    let mut attached = root();
    attached.attachments = vec!["notes.txt".into()];
    for edited in [comment("root", None, "Drop the rounding."), attached] {
        let refused = test
            .client
            .service
            .document(session.clone(), save(vec![edited]))
            .await
            .err()
            .context("a sent comment changed")?;
        assert_eq!(
            refused.to_string(),
            "This comment was already sent. Add a follow-up instead."
        );
    }
    let saved = open_review(&test, &plan, "after-refusal").await?;
    assert_eq!(saved.annotation, [root()]);

    for annotation in [vec![root(), follow()], Vec::new()] {
        let request = save(annotation.clone());
        test.client
            .service
            .document(session.clone(), request)
            .await?;
        let name = format!("after-{}", annotation.len());
        let saved = open_review(&test, &plan, &name).await?;
        assert_eq!(saved.annotation, annotation);
    }
    test.shutdown().await
}

async fn open_review(
    test: &forge_test::SessionFixture,
    plan: &PlanRecord,
    name: &str,
) -> Result<forge_harness::harness::sessions::OpenedReview> {
    let request = review(plan, name, None);
    let reply = test
        .client
        .service
        .document(Some(test.session.clone()), request)
        .await?;
    opened_review(review_response(reply)?)
}

#[tokio::test]
async fn suggestion_shows_verified_scope_beyond_the_selection() -> Result<()> {
    use forge_test::prelude::*;
    let root = transcript_repository()?;
    let file = root.path().join("orchard.rs");
    std::fs::write(
        &file,
        "fn harvest() {\n    pick();\n    sort();\n    wash();\n    pack();\n    ship();\n}\n",
    )?;
    let mut test = SessionFixture::builder()
        .state(TestState::from(root))
        .open()
        .await?;
    let transcript = Transcript::open(&test, WidthProfile::default()).await?;
    test.provider()
        .respond("```suggestion 6-6\n    store();\n```")
        .await?;
    test.chat("```rust orchard.rs#L6-L6\n    ship();\n```")
        .await?;
    let frame = transcript.highlight().await?;
    let preview = frame
        .block
        .iter()
        .find(|block| !block.metadata.gutter.is_empty())
        .with_context(|| format!("missing suggestion in {:?}", text(&frame)))?;
    assert!(
        preview
            .text
            .rows()
            .any(|line| line.contains("fn harvest()")),
        "{:?}",
        preview.text.wire_rows()
    );
    for token in ["harvest", "store"] {
        assert!(
            preview.metadata.visible_decoration.iter().any(|span| {
                let start = span.range.start;
                span.capture.ends_with(".rust")
                    && preview
                        .text
                        .row(start.row)
                        .and_then(|line| line.get(start.column..span.range.end.column))
                        == Some(token)
            }),
            "missing Rust highlight for {token}"
        );
    }
    let applied = transcript
        .suggest_source("orchard.rs", "    store();\n")
        .await?;
    assert!(text(&applied).contains("Diff applied"));
    let stale = transcript
        .suggest_source("orchard.rs", "    discard();\n")
        .await?;
    assert!(text(&stale).contains("Suggestion outdated"));
    let undo = transcript
        .suggest_source("orchard.rs", "    ship();\n")
        .await?;
    assert!(
        undo.block
            .iter()
            .any(|block| !block.metadata.gutter.is_empty())
    );
    test.shutdown().await
}

#[tokio::test]
async fn suggestion_pages_follow_the_reply_without_reloading_the_parent() -> Result<()> {
    use forge_test::prelude::*;

    let state = TestState::new()?;
    std::fs::write(state.path().join("a.lua"), "one\n")?;
    let mut test = SessionFixture::builder()
        .state(state.clone())
        .open()
        .await?;
    let reply = format!(
        "Before.\n\n```suggestion 1-1\n{}```\n\nAfter.",
        "two\n".repeat(260)
    );
    test.provider().respond(reply).await?;
    test.chat("```lua a.lua#L1-L1\none\n```").await?;
    let session = test.session.clone();
    test.shutdown().await?;
    let test = SessionFixture::builder()
        .state(state)
        .resume(session)
        .open()
        .await?;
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
        assert!(sync.snapshot.is_none());
        assert!(!sync.patch.is_empty());
    }
    transcript
        .resize(WidthProfile {
            columns: 96,
            ..WidthProfile::default()
        })
        .await?;
    let resized = transcript.snapshot().await?;
    assert!(resized.block.iter().any(|block| {
        block.metadata.gutter.len() == 261 && block.text.rows().any(|row| row.contains("After."))
    }));
    test.shutdown().await
}

#[tokio::test]
async fn review_feedback_includes_only_each_comments_ancestors() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let plan = super::plan_review::submit_plan(&mut test).await?;
    let prompt = request_revision(
        &mut test,
        &plan,
        vec![
            comment("root", None, "Clarify this rounding rule."),
            comment("follow", Some("root"), "Explain negative halves."),
            comment("sibling", Some("root"), "Check overflow."),
            comment("nested", Some("follow"), "Include a worked example."),
        ],
    )
    .await?;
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

#[tokio::test]
async fn revision_summary_folds_feedback_and_multiline_discussion_messages() -> Result<()> {
    use forge_plan::PlanReviewComment;
    use forge_transcript::action::TranscriptAction;

    let mut test = forge_test::SessionFixture::builder().open().await?;
    let plan = super::plan_review::submit_plan(&mut test).await?;
    let transcript = Transcript::open(&test, WidthProfile::default()).await?;
    let mut pan = comment("pan", None, "Grease the pan.");
    pan.source.review = Some(PlanReviewComment {
        body: pan.source.body.clone(),
        annotation_id: Some(pan.id.clone()),
        thread_id: None,
        messages: Vec::new(),
    });
    let comments = vec![recipe_feedback(), pan];
    let prompt = request_revision(&mut test, &plan, comments).await?;
    assert!(prompt.contains("Conversation context:") && prompt.contains("Requested change:"));

    let frame = transcript.snapshot().await?;
    let heading = frame
        .block
        .iter()
        .find(|block| {
            block
                .text
                .rows()
                .any(|row| row.contains("Plan revision requested"))
        })
        .with_context(|| format!("missing revision request in {}", text(&frame)))?;
    transcript
        .expand(&frame, 1, |node| node.id.0 == heading.id.0)
        .await?;
    let frame = transcript.snapshot().await?;
    let headings = frame
        .block
        .iter()
        .filter(|block| {
            block
                .text
                .row(0)
                .is_some_and(|row| row.contains("Overview"))
        })
        .map(|block| block.id.clone())
        .collect::<Vec<_>>();
    assert_eq!(headings.len(), 2, "{}", text(&frame));
    assert!(!text(&frame).contains("How hot is the syrup?"));
    transcript
        .expand(&frame, 2, |node| node.id.0 == headings[0].0)
        .await?;
    let frame = transcript.snapshot().await?;
    let summary = text(&frame);
    assert!(!summary.contains("Conversation context:") && !summary.contains("Requested change:"));
    assert!(!summary.contains("Grease the pan.") && !summary.contains("Avoid plastic."));
    for body in [
        "Use a metal bowl.",
        "Cool the syrup.",
        "Add the oats later.",
    ] {
        let block = feedback_row(&frame, body)?;
        assert_eq!(block.text.row_count(), 1);
        assert!(block.metadata.fold.iter().any(|fold| fold.closed));
        assert_eq!(feedback_marker(block), Some("▸"));
    }
    for (body, marker) in [("How hot is the syrup?", "●"), ("Warm.", "○")] {
        let block = feedback_row(&frame, body)?;
        assert_eq!(block.text.row_count(), 1);
        assert!(block.metadata.fold.is_empty());
        assert_eq!(feedback_marker(block), Some(marker));
    }
    let row = feedback_row(&frame, "Warm.")?;
    let action = transcript.activate(&frame, &row.id.0, 3).await?;
    assert!(matches!(
        action,
        TranscriptAction::PlanReview {
            plan_id,
            revision,
            thread_id: Some(thread),
            reply_index: Some(1),
            ..
        } if plan_id == plan.id && revision == plan.model_revision && thread == "ingredients"
    ));
    let prompt = feedback_row(&frame, "Use a metal bowl.")?;
    transcript
        .expand(&frame, 4, |node| node.id.0 == prompt.id.0)
        .await?;
    let frame = transcript.snapshot().await?;
    assert!(text(&frame).contains("Avoid plastic."));
    assert!(!text(&frame).contains("Wait until it firms."));
    let request = feedback_row(&frame, "Add the oats later.")?;
    transcript
        .expand(&frame, 5, |node| node.id.0 == request.id.0)
        .await?;
    let frame = transcript.snapshot().await?;
    assert!(text(&frame).contains("Wait until it firms."));
    transcript
        .expand(&frame, 6, |node| node.id.0 == headings[1].0)
        .await?;
    feedback_row(&transcript.snapshot().await?, "Grease the pan.")?;
    test.shutdown().await
}

fn feedback_row<'frame>(
    frame: &'frame BufferSnapshot,
    message: &str,
) -> Result<&'frame BufferBlock> {
    frame
        .block
        .iter()
        .find(|block| {
            block
                .text
                .row(0)
                .is_some_and(|row| row.trim().trim_start_matches(['●', '○', '▸']).trim() == message)
        })
        .with_context(|| format!("missing feedback heading {message:?} in {}", text(frame)))
}

fn feedback_marker(block: &BufferBlock) -> Option<&str> {
    block
        .metadata
        .layout
        .as_ref()?
        .marker
        .as_ref()
        .map(|marker| marker.text.as_str())
}

fn recipe_feedback() -> ReviewAnnotation {
    use forge_plan::{PlanReviewComment, PlanReviewMessage, PlanReviewMessageKind};

    let body = "Add the oats later.\n\nWait until it firms.";
    let mut feedback = comment("oat-recipe", None, body);
    feedback.source.thread_context = Some(
        "How hot is the syrup?\n\nWarm.\n\nUse a metal bowl.\n\nAvoid plastic.\n\nCool the syrup.\n\nCover it while waiting."
            .into(),
    );
    feedback.source.review = Some(PlanReviewComment {
        body: body.into(),
        annotation_id: Some("oat-recipe".into()),
        thread_id: Some("ingredients".into()),
        messages: [
            (PlanReviewMessageKind::Prompt, "How hot is the syrup?", 0),
            (PlanReviewMessageKind::Response, "Warm.", 1),
            (
                PlanReviewMessageKind::Prompt,
                "Use a metal bowl.\n\nAvoid plastic.",
                2,
            ),
            (
                PlanReviewMessageKind::Response,
                "Cool the syrup.\n\nCover it while waiting.",
                3,
            ),
        ]
        .into_iter()
        .map(|(kind, body, reply_index)| PlanReviewMessage {
            kind,
            body: body.into(),
            reply_index,
        })
        .collect(),
    });
    feedback
}

async fn request_revision(
    test: &mut forge_test::SessionFixture,
    plan: &PlanRecord,
    draft_annotation: Vec<ReviewAnnotation>,
) -> Result<String> {
    let session = &test.session;

    let client = &mut test.client;
    let document = DocumentId("thread".into());
    let view = ViewId("review".into());
    let opened = client
        .service
        .document(Some(session.clone()), review(plan, "thread", None))
        .await?;
    let opened = opened_review(review_response(opened)?)?;
    let block = opened
        .snapshot
        .block
        .first()
        .context("plan review is empty")?;
    let position = forge_buffer::block::TextPosition { row: 0, column: 0 };
    let hold = client.hold(session).await?;
    client
        .rpc(
            Some(session),
            RequestPlanChanges {
                operation_id: "follow-ups".into(),
                review: DocumentInput {
                    document,
                    view,
                    sequence: InputSequence(1),
                    action: "submit".into(),
                    revision: opened.snapshot.revision,
                    block: block.id.clone(),
                    position,
                    target: block.target_at(position).cloned(),
                },
                draft_source_digest: opened.saved_source_digest().to_owned(),
                draft_annotation,
            },
        )
        .await?;
    client.wait(session, &hold).await
}

fn comment(id: &str, parent: Option<&str>, body: &str) -> ReviewAnnotation {
    ReviewAnnotation {
        id: id.into(),
        parent_id: parent.map(str::to_owned),
        source: PlanAnnotationInput {
            start_line: 1,
            end_line: 1,
            body: body.into(),
            attachments: Vec::new(),
            thread_context: None,
            review: None,
            diff: None,
        },
        attachments: Vec::new(),
    }
}

fn review(plan: &PlanRecord, name: &str, revision: Option<u32>) -> ViewRequest {
    ViewRequest::PlanOpen {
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
