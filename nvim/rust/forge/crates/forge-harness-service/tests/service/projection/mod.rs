//! Observe document revisions at deterministic provider boundaries.
mod transcript;
use forge_buffer::block::BufferBlock;
use forge_buffer::{
    identity::{DocumentId, InputSequence, ViewId},
    input::DocumentInput,
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_harness::buffer::session::PresentationRequest;
use forge_harness::error::{Context, Result};
use forge_harness::plan::{PlanAnnotationInput, PlanRecord, ReviewAnnotation};
use forge_harness::protocol::plan::RequestPlanChanges;
use forge_provider_api::{TestMessageContent, Todo, TodoStatus, testing::TestPromptStep};
use forge_test::provider::step::barrier;
pub(super) use transcript::{Transcript, text};

/// Keep the test host's locked state files outside Git checkpoint capture.
fn transcript_repository() -> Result<tempfile::TempDir> {
    let root = forge_test_support::git_repository();
    std::fs::create_dir_all(root.path().join(".git/info"))?;
    std::fs::write(
        root.path().join(".git/info/exclude"),
        "/data/\n/.forge.json\n/.mock/\n",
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
    let mut test = Test::new().state(state.clone()).await?;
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
    let resumed = Test::new().state(state).resume(session).await?;
    let transcript = Transcript::open(&resumed, WidthProfile::default()).await?;
    let saved = text(&transcript.highlight().await?);
    assert_eq!(saved.matches(single).count(), 2, "{saved}");
    assert!(saved.contains(pair), "{saved}");
    assert!(!saved.contains("later"));
    resumed.shutdown().await
}

#[tokio::test]
async fn signed_response_preview_survives_reopening() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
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

    let mut test = forge_test::Test::new().await?;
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
        report: TurnUsageReport::accounting(UsageReportId::new(id)?, 30, Some(usage), None)?,
    })
}

/// A role reported for an earlier message must never pin the live output.
#[tokio::test]
async fn newest_prose_replaces_an_earlier_answer_before_classification() -> Result<()> {
    use forge_test::provider::step::{commentary, read_file, response};
    let mut test = forge_test::Test::new().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    let observed = |label: &str| TestPromptStep::Todos {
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
            observed("Read notes"),
            barrier("read"),
            TestPromptStep::UnclassifiedMessageStart {
                item: "next".into(),
                text: "New".into(),
            },
            TestPromptStep::MessageDelta {
                item: "next".into(),
                text: " text".into(),
            },
            observed("Draft arrived"),
            barrier("draft"),
            TestPromptStep::MessageCompletion {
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
        while !text(&transcript.sync(revision).await?.status).contains(label) {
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

/// A canceled draft must not reappear as a saved answer.
#[tokio::test]
async fn reopened_cancellation_has_no_live_output() -> Result<()> {
    let mut test = forge_test::Test::new().await?;
    let transcript = Transcript::open(&test, Default::default()).await?;
    test.provider()
        .turn([
            forge_test::provider::step::commentary("Reading notes"),
            TestPromptStep::UnclassifiedMessageStart {
                item: "draft".into(),
                text: "Unfinished reply".into(),
            },
            barrier("draft"),
        ])
        .await?;
    let submission = test.submit("Review notes").await?;
    test.client.wait(&test.session, "draft").await?;
    while !text(&transcript.snapshot().await?).contains("Unfinished reply") {
        tokio::task::yield_now().await;
    }
    test.client.stop(&test.session, "cancel-draft").await?;
    assert_eq!(
        test.settled(&submission).await?.state(),
        forge_harness::exchange::ExchangeState::Cancelled
    );
    transcript.reopen().await?;
    let saved = text(&transcript.snapshot().await?);
    assert!(
        saved.contains("Review notes")
            && !saved.contains("Unfinished reply")
            && !saved.contains("Reading notes"),
        "{saved}"
    );
    test.shutdown().await
}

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
        let sync = transcript.sync(frame.revision).await?;
        if text(&frame).contains(expected) && text(&sync.status).contains(progress) {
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
    let first = call(open("original", None))
        .await?
        .into_review()?
        .into_opened()
        .context("missing opened review")?;
    call(open("stale", None)).await?;
    let save = |name: &str, body: &str| PresentationRequest::PlanSaveAnnotations {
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
    let reopened = call(open("reopened", None))
        .await?
        .into_review()?
        .into_opened()
        .context("missing opened review")?;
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
    let saved = call(open("submitted", Some(1)))
        .await?
        .into_review()?
        .into_opened()
        .context("missing opened review")?;
    assert_eq!(saved.snapshot.block, first.snapshot.block);
    test.shutdown().await
}

#[tokio::test]
async fn suggestion_shows_verified_scope_beyond_the_selection() -> Result<()> {
    use forge_test::prelude::*;
    let root = transcript_repository()?;
    let file = root.path().join("orchard.rs");
    std::fs::write(&file, "fn harvest() {\n    pick();\n    sort();\n    wash();\n    pack();\n    ship();\n}\n")?;
    let mut test = Test::new().state(TestState::from(root)).await?;
    let transcript = Transcript::open(&test, WidthProfile::default()).await?;
    test.provider().respond("```suggestion 6-6\n    store();\n```").await?;
    test.chat("```rust orchard.rs#L6-L6\n    ship();\n```").await?;
    let frame = transcript.highlight().await?;
    let preview = frame.block.iter().find(|block| !block.metadata.gutter.is_empty())
        .with_context(|| format!("missing suggestion in {:?}", text(&frame)))?;
    assert!(preview.text.rows().any(|line| line.contains("fn harvest()")), "{:?}", preview.text.wire_rows());
    for token in ["harvest", "store"] {
        assert!(preview.metadata.visible_decoration.iter().any(|span| {
            let start = span.range.start;
            span.capture.ends_with(".rust")
                && preview.text.row(start.row).and_then(|line| line.get(start.column..span.range.end.column)) == Some(token)
        }), "missing Rust highlight for {token}");
    }
    let applied = transcript.suggest_source("orchard.rs", "    store();\n").await?;
    assert!(text(&applied).contains("Diff applied"));
    let stale = transcript.suggest_source("orchard.rs", "    discard();\n").await?;
    assert!(text(&stale).contains("Suggestion outdated"));
    let undo = transcript.suggest_source("orchard.rs", "    ship();\n").await?;
    assert!(undo.block.iter().any(|block| !block.metadata.gutter.is_empty()));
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
        assert!(sync.snapshot.is_none());
        assert!(!sync.patch.is_empty());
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
    let opened = opened
        .into_review()?
        .into_opened()
        .context("missing opened review")?;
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
                draft_annotation: vec![
                    comment("root", None, "Clarify this rounding rule."),
                    comment("follow", Some("root"), "Explain negative halves."),
                    comment("sibling", Some("root"), "Check overflow."),
                    comment("nested", Some("follow"), "Include a worked example."),
                ],
            },
        )
        .await?;
    let prompt = client.wait(session, &hold).await?;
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
            diff: None,
        },
        attachments: Vec::new(),
        anchor: None,
    }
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
