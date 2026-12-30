use {
  forge_buffer::{identity::BlockId, width::WidthProfile},
  forge_markdown::{
    markdown::{MarkdownRenderer, RenderedMarkdown},
    suggestion::{SuggestionTarget, preview::{SuggestionPages, embed_preview}},
  },
};

fn render(replacement: &str) -> RenderedMarkdown {
  render_pages(replacement, None, 1).0
}

fn render_pages(
  replacement: &str,
  retained: Option<&SuggestionPages>,
  pages: usize,
) -> (RenderedMarkdown, SuggestionPages) {
  let target = SuggestionTarget {
    path: "nvim/init.lua".into(),
    language: "lua".into(),
    first_line: 5,
    lines: vec!["call()".into()],
  };
  let mut rendered = MarkdownRenderer::render(
    BlockId("reply".into()),
    &format!("Before.\n\n```suggestion 5-5\n{replacement}```\n\nAfter."),
    &WidthProfile::default(),
  )
  .unwrap();
  let stream = embed_preview(&mut rendered, &target, retained, pages)
    .unwrap()
    .unwrap();
  rendered.block.validate().unwrap();
  (rendered, stream)
}

#[test]
fn suggestion_comment_preserves_context_and_original_target() {
  let rendered = render("-- comment\ncall()\n");
  let preview = rendered.suggestion.unwrap();
  let rows: Vec<_> = rendered.block.text.rows().collect();
  let first = preview.rows.start;
  assert!(rows[first].ends_with("nvim/init.lua +1 -0"));
  assert_eq!(rows[first + 1], "@@ +1 -0");
  assert_eq!(&rows[first + 2..preview.rows.end], &["-- comment", "call()"]);
  assert!(
    rows[preview.rows.end..]
      .iter()
      .any(|row| row.contains("After."))
  );
  let metadata = rendered.block.metadata;
  for (capture, expected) in [("ForgeDeleteRange", "-0"), ("ForgeAddRange", "+1")] {
    let span = metadata
      .decoration
      .iter()
      .find(|mark| mark.range.start.row == first + 1 && mark.capture == capture)
      .expect("missing suggestion hunk range highlight");
    assert_eq!(&rows[first + 1][span.range.start.column..span.range.end.column], expected);
  }
  assert_eq!(metadata.fold.len(), 2);
  assert_eq!(metadata.fold[0].start.row, first + 1);
  assert_eq!(metadata.fold[1].start.row, first);
  assert!(
    metadata
      .fold
      .iter()
      .all(|fold| fold.end.position.row == preview.rows.end)
  );
  let gutter = &metadata.gutter;
  assert_eq!(gutter.len(), 2);
  assert_eq!(gutter[0].position.row, first + 2);
  assert_eq!(gutter[0].chunk[2].text.trim(), "5");
  assert_eq!(gutter[1].chunk[0].text.trim(), "5");
  assert_eq!(gutter[1].chunk[2].text.trim(), "6");
  assert!(
    rendered
      .code
      .iter()
      .any(|code| code.language == "lua" && code.row.len() == 2)
  );
  let target = metadata
    .target
    .iter()
    .find(|target| target.id == preview.target)
    .unwrap();
  assert_eq!(target.range.start.row..target.range.end.row, preview.rows);
  assert_eq!(preview.edit.original, ["call()"]);
  assert_eq!(preview.edit.replacement, ["-- comment", "call()"]);
}

#[test]
fn suggestion_empty_body_deletes_one_line() {
  let rendered = render("");
  let preview = rendered.suggestion.unwrap();
  assert!(preview.edit.replacement.is_empty());
  assert!(rendered.block.text.rows().any(|row| row.ends_with("+0 -1")));
  assert!(rendered.block.text.rows().any(|row| row == "@@ +0 -1"));
  assert!(
    rendered
      .block
      .metadata
      .decoration
      .iter()
      .any(|span| span.capture == "ForgeDeleteBg")
  );
}

#[test]
fn suggestion_across_pages_keeps_one_heading_and_all_source_rows() {
  let replacement = "new()\n".repeat(260);
  let (first, stream) = render_pages(&replacement, None, 1);
  assert_eq!(first.block.metadata.gutter.len(), 128);
  assert_eq!(first.block.metadata.section[0].revision, 1);
  assert_eq!(first.suggestion.unwrap().edit.replacement.len(), 260);
  let (second, successor) = render_pages(&replacement, Some(&stream), 2);
  assert_eq!(second.block.metadata.gutter.len(), 256);
  assert_eq!(second.block.metadata.section[0].revision, 2);
  assert_eq!(stream.pages(), 1);
  assert_eq!(successor.pages(), 2);
  let (rendered, _) = render_pages(&replacement, Some(&successor), 3);
  assert!(rendered.block.metadata.section.is_empty());
  assert_eq!(
    rendered
      .block
      .text
      .rows()
      .filter(|row| row.starts_with("@@"))
      .count(),
    1
  );
  assert_eq!(rendered.block.metadata.gutter.len(), 261);
  assert!(
    rendered
      .block
      .text
      .rows()
      .any(|row| row.ends_with("+260 -1"))
  );
  for capture in ["ForgeAddBg", "ForgeDeleteBg"] {
    assert!(
      rendered
        .block
        .metadata
        .decoration
        .iter()
        .any(|span| span.capture == capture)
    );
  }
}
