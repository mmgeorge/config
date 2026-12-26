use std::{
    sync::Arc,
    time::{Duration, Instant},
};

use forge_buffer::{identity::BlockId, width::WidthProfile};
use forge_diff_view::{code::analyze_code, view::illustration};
use forge_markdown::markdown::{MarkdownRenderer, RenderedMarkdown};
use forge_syntax::{
    syntax::SourceAnalysis,
    workers::{AnalysisPool, PoolLimits},
};

fn render(text: &str) -> RenderedMarkdown {
    let mut rendered = MarkdownRenderer::render_transcript(
        BlockId("reply".into()),
        text,
        &WidthProfile::default(),
    )
    .unwrap();
    illustration::render_fences(&mut rendered).unwrap();
    rendered.block.validate().unwrap();
    rendered
}

#[test]
fn illustrative_changes_merge_and_emphasize_changed_bytes() {
    let reply = "```diff\n- const café = 5\n+ const café = 8\n```";
    let rendered = render(reply);
    let block = rendered.block;
    assert_eq!(block.text.wire_rows(), ["diff", "~ const café = 8"]);
    assert!(block.metadata.target.is_empty());
    let removed = block
        .metadata
        .gutter
        .iter()
        .find(|g| g.chunk[0].capture == "ForgeInlineRemovedText")
        .unwrap();
    assert_eq!(removed.chunk[0].text, "5");
    let span = block
        .metadata
        .visible_decoration
        .iter()
        .find(|s| s.capture == "ForgeInlineAddBg")
        .unwrap();
    assert_eq!(span.range.start, removed.position);
    assert_eq!(
        &block.text.row(1).unwrap()[span.range.start.column..span.range.end.column],
        "8"
    );
    let segment = block
        .metadata
        .markdown_segment
        .iter()
        .find(|s| s.display.start.row == 1)
        .unwrap();
    assert_eq!(&reply[segment.source.clone()], "+ const café = 8");
}

#[tokio::test]
async fn illustrative_typescript_highlights_merged_source_after_the_sign() {
    let mut rendered = render("```diff:typescript\n- const value = 5\n+ const value = 8\n```");
    let engine = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    })));
    analyze_code(
        &mut rendered.block,
        &rendered.code,
        &engine,
        Instant::now() + Duration::from_secs(5),
    )
    .await
    .unwrap();
    rendered.block.validate().unwrap();
    assert_eq!(rendered.block.text.row(0), Some("diff:typescript"));
    assert_eq!(rendered.block.text.row(1), Some("~ const value = 8"));
    assert!(
        rendered
            .block
            .metadata
            .visible_decoration
            .iter()
            .any(|span| {
                span.capture.ends_with(".typescript")
                    && span.range.start.row == 1
                    && span.range.start.column == 2
            })
    );
}

#[test]
fn illustrative_merge_preserves_both_numbers_and_following_fences() {
    let rendered = render(
        "```diff:rust\n@@ -31 +52 @@\n-#[derive(Debug)]\n+#[derive(Debug, Copy)]\n```\n\n```suggestion 8-8\nmint()\n```",
    );
    let gutter = rendered
        .block
        .metadata
        .gutter
        .iter()
        .find(|g| g.chunk.len() > 2)
        .unwrap();
    assert_eq!(gutter.chunk[0].text.trim(), "31");
    assert_eq!(gutter.chunk[2].text.trim(), "52");
    assert_eq!(
        rendered.block.text.row(gutter.position.row),
        Some("~#[derive(Debug, Copy)]")
    );
    let start = rendered.suggestion_fence[0].rows.start;
    assert_eq!(rendered.block.text.row(start), Some("mint()"));
}

#[test]
fn illustrative_body_cannot_claim_a_repository_link() {
    let rendered = render(
        "```diff src/lib.rs@main#L2-L3\n- old\n+ new\n```\n\n```diff src/lib.rs@main#L4-L5\n```",
    );
    assert_eq!(
        rendered.block.text.row(0),
        Some("diff src/lib.rs@main#L2-L3")
    );
    assert!(rendered.link.is_empty());
    assert_eq!(rendered.linked_diff.len(), 1);
    let link = &rendered.linked_diff[0];
    assert_eq!(
        rendered.block.text.row(link.row),
        Some("diff src/lib.rs@main#L4-L5")
    );
}

#[test]
fn illustrative_hunks_number_only_lines_present_on_each_side() {
    let rendered = render("```diff\n@@ -41,2 +46,2 @@\n start\n-old\n+new\n```");
    let gutters = &rendered.block.metadata.gutter;
    let numbers: Vec<_> = gutters
        .iter()
        .map(|gutter| (gutter.chunk[0].text.trim(), gutter.chunk[2].text.trim()))
        .collect();
    assert_eq!(numbers, [("41", "46"), ("42", ""), ("", "47")]);
}

#[test]
fn illustrative_changes_leave_text_and_file_headers_neutral() {
    let rendered = render(
        "```text\n- note\n+ next\n```\n\n```diff\n--- a/file\n+++ b/file\n@@ -2 +2 @@\n+ new\n```",
    );
    let block = rendered.block;
    assert_eq!(block.text.row(0), Some("text"));
    let changes: Vec<_> = block
        .metadata
        .decoration
        .iter()
        .filter(|span| matches!(span.capture.as_str(), "ForgeAddBg" | "ForgeDeleteBg"))
        .map(|span| block.text.row(span.range.start.row).unwrap())
        .collect();
    assert_eq!(changes, ["+ new"]);
}
