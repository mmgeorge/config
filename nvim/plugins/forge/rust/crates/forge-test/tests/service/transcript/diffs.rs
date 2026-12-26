//! Exercise captured comparison rows and controls through the editor's document service.
use super::{Transcript, text, transcript_repository};
use forge_buffer::{
    block::TextPosition, node::NodeKind, patch::BufferSnapshot, width::WidthProfile,
};
use forge_diff::DiffVisibility;
use forge_harness::error::{Context, Result};
use forge_harness::harness::sessions::SessionViewReply;
use forge_harness::session::{
    ApprovalMode,
    timeline::{ViewReply, ViewRequest, diff_view::DiffUpdate},
};
use forge_test::prelude::{SessionFixture, TestState};
use forge_test::protocol::settings::ConfigureSession;
use forge_test::provider::step::{response, write_file};

const FILE: &str = "shelves.rs";
const BEFORE: &str =
    "pub fn arrange_shelves() {\n    sort_by_height();\n}\nfn reserve() { mark_pending(); }\n";
const AFTER: &str =
    "pub fn arrange_shelves() {\n    sort_by_color();\n}\nfn reserve() { mark_ready(); }\n";
const LATER: &str = "unrelated later worktree content\n";

#[tokio::test]
async fn captured_diff_preserves_visibility_and_lazy_declarations_across_resize() -> Result<()> {
    let (test, transcript, files) = open_checkpoint(BEFORE, AFTER).await?;
    assert!(!text(&files).contains("sort_by_color();"));
    std::fs::write(test.state.path().join(FILE), LATER)?;
    transcript
        .expand(&files, 2, |node| node.kind == NodeKind::File)
        .await?;
    let semantic = toggle(&transcript, 3, "toggle_presentation").await?;
    assert!(text(&semantic).contains("pub fn arrange_shelves()"));
    assert!(!text(&semantic).contains("sort_by_color();"));

    let public = toggle(&transcript, 4, "toggle_visibility").await?;
    assert!(!text(&public).contains("reserve"));
    let declaration = public
        .block
        .iter()
        .find_map(|block| {
            block.metadata.node.as_ref().filter(|_| {
                block
                    .text
                    .row(0)
                    .is_some_and(|row| row.contains("pub fn arrange_shelves()"))
            })
        })
        .context("missing public declaration")?;
    transcript
        .expand(&public, 5, |node| node.id == declaration.id)
        .await?;
    let expanded = text(&transcript.snapshot().await?);
    assert!(expanded.contains("sort_by_color();") && !expanded.contains("reserve"));

    transcript
        .resize(WidthProfile {
            columns: 96,
            ..Default::default()
        })
        .await?;
    let SessionViewReply::Transcript(ViewReply::Snapshot {
        snapshot,
        diff_view,
    }) = transcript.snapshot_reply().await?
    else {
        forge_harness::bail!("expected a transcript snapshot after resize");
    };
    let options = diff_view.context("missing recovered diff controls")?;
    assert_eq!(options.visibility, DiffVisibility::Public);
    assert_ne!(options.presentation, Default::default());
    let resized = text(&snapshot);
    assert!(resized.contains("sort_by_color();") && !resized.contains("reserve"));

    let full = text(&toggle(&transcript, 6, "toggle_presentation").await?);
    assert!(
        full.contains("sort_by_color();") && !full.contains("reserve"),
        "{full}"
    );
    let all = text(&toggle(&transcript, 7, "toggle_visibility").await?);
    assert!(
        all.contains("sort_by_color();") && all.contains("mark_ready();"),
        "{all}"
    );
    assert!(!all.contains(LATER.trim_end()), "{all}");
    test.shutdown().await
}

#[tokio::test]
async fn captured_diff_gap_pages_once_and_exposes_the_editor_recording() -> Result<()> {
    let leading = (1..22)
        .map(|index| format!("    put_book({index});\n"))
        .collect::<String>();
    let source = |edit: &str| format!("pub fn arrange_shelves() {{\n{leading}\n{edit}\n}}\n");
    let (test, transcript, files) =
        open_checkpoint(&source(""), &source("    open_shelf();\n")).await?;
    std::fs::write(test.state.path().join(FILE), LATER)?;
    transcript
        .expand(&files, 2, |node| node.kind == NodeKind::File)
        .await?;
    let frame = transcript.snapshot().await?;
    let (block, gap) = frame
        .block
        .iter()
        .find_map(|block| block.metadata.gaps.first().map(|gap| (block, gap)))
        .context("missing captured context")?;
    assert_eq!(block.text.row(gap.row), Some(""));
    let mut recorded = gap.clone();
    recorded.id = "timeline:gap".into();
    forge_test_support::protocol::assert_matches_recording("timeline-gap.json", &recorded);

    let input = transcript.input_at(
        &frame,
        3,
        block,
        TextPosition {
            row: gap.row,
            column: 0,
        },
        format!("source_gap:up:{}:{}", gap.remaining, gap.id),
    );
    let applied = transcript
        .call(ViewRequest::DiffInput {
            input: input.clone(),
        })
        .await?;
    assert!(matches!(
        applied,
        SessionViewReply::Diff(DiffUpdate::Changed { .. })
    ));
    let current = transcript.snapshot().await?;
    let rendered = text(&current);
    assert!(
        rendered.contains("put_book(13);") && !rendered.contains("put_book(12);"),
        "{rendered}"
    );
    let replay = transcript.call(ViewRequest::DiffInput { input }).await;
    assert!(replay.is_err());
    let after_replay = transcript.snapshot().await?;
    assert_eq!(after_replay.revision, current.revision);
    let gap = after_replay
        .block
        .iter()
        .find(|row| row.id == block.id)
        .and_then(|row| row.metadata.gaps.first())
        .context("missing partially expanded gap")?;
    assert_eq!(gap.remaining, 12);
    test.shutdown().await
}

async fn open_checkpoint(
    before: &str,
    after: &str,
) -> Result<(SessionFixture, Transcript, BufferSnapshot)> {
    let root = transcript_repository()?;
    let file = root.path().join(FILE);
    std::fs::write(&file, before)?;
    forge_git::test_support::stage_and_commit(root.path(), &[FILE], "Set up shelves");
    let mut test = SessionFixture::builder()
        .state(TestState::from(root))
        .open()
        .await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().approval_mode(ApprovalMode::Allow),
        )
        .await?;
    test.provider()
        .turn([write_file(&file, after), response("Shelves arranged")])
        .await?;
    test.chat("Arrange the shelves").await?;
    test.wait_idle().await?;

    let transcript = Transcript::open(&test, Default::default()).await?;
    let frame = transcript.snapshot().await?;
    transcript
        .expand(&frame, 1, |node| node.id.0.ends_with(":results:changes"))
        .await?;
    let files = transcript.snapshot().await?;
    assert!(text(&files).contains(FILE));
    Ok((test, transcript, files))
}

async fn toggle(transcript: &Transcript, sequence: u64, action: &str) -> Result<BufferSnapshot> {
    let frame = transcript.snapshot().await?;
    let file = frame
        .block
        .iter()
        .find(|block| {
            block
                .metadata
                .node
                .as_ref()
                .is_some_and(|node| node.kind == NodeKind::File)
        })
        .context("missing file heading")?;
    let row = TextPosition { row: 0, column: 0 };
    let input = transcript.input_at(&frame, sequence, file, row, action);
    let changed = transcript.call(ViewRequest::DiffInput { input }).await?;
    assert!(matches!(
        changed,
        SessionViewReply::Diff(DiffUpdate::Changed { .. })
    ));
    transcript.snapshot().await
}
