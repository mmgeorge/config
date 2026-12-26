use forge_buffer::{
    ContractError,
    block::{TextPosition, TextRange},
    identity::BlockId,
    width::WidthProfile,
};
use forge_markdown::markdown::{
    LinkedCodeFence, MarkdownLinkKind, MarkdownRenderer, RenderedMarkdown, stream::MarkdownStream,
};
use forge_markdown::suggestion::{
    SuggestionFence, SuggestionOutcome, SuggestionTarget, embed_preview, interpret,
};
use std::collections::HashMap;

fn row_range(row: usize, start: usize, end: usize) -> TextRange {
    TextRange {
        start: TextPosition { row, column: start },
        end: TextPosition { row, column: end },
    }
}

#[test]
fn markdown_headings_use_their_theme_groups_on_each_rendered_row() -> Result<(), ContractError> {
    let profile = WidthProfile::default();
    let source =
        "# One\n\n## Two\n\n### Three\n\n#### Four\n\n##### Five\n\n###### Six\n\nSetext\n------";
    let rendered =
        MarkdownRenderer::render_transcript(BlockId("headings".into()), source, &profile)?;
    for (row, level, heading) in [
        (0, 1, "One"),
        (2, 2, "Two"),
        (4, 3, "Three"),
        (6, 4, "Four"),
        (8, 5, "Five"),
        (10, 6, "Six"),
        (12, 2, "Setext"),
    ] {
        assert_eq!(rendered.block.text.row(row), Some(heading));
        for (suffix, priority) in [("", 110), ("Bg", 90)] {
            assert!(rendered.block.metadata.decoration.iter().any(|span| {
                span.capture == format!("ForgeMarkdownH{level}{suffix}")
                    && span.range == row_range(row, 0, heading.len())
                    && span.priority == priority
            }));
        }
    }
    Ok(())
}

#[test]
fn wrapped_table_maps_each_visible_cell_and_wrap_join() -> Result<(), ContractError> {
    let source = "| Left | Right | Empty |\n| --- | ---: | --- |\n| e\u{301}moji 🦀 wraps with words | [first](https://example.com) and the last words | |";
    let id = BlockId("table".into());
    for columns in [27, 80] {
        let width = WidthProfile {
            columns,
            ..WidthProfile::default()
        };
        let rendered = MarkdownRenderer::render_transcript(id.clone(), source, &width)?;
        let block = rendered.block;
        assert!(block.text.row(0).unwrap().starts_with('┌'));
        assert!(
            block
                .text
                .row(block.text.row_count() - 1)
                .unwrap()
                .starts_with('└')
        );
        for row in block.text.rows() {
            assert!(width.cells(row, 0)? <= columns, "{row:?}");
        }
        let cell = block
            .metadata
            .markdown_segment
            .iter()
            .find(|item| source[item.source.clone()].contains("first"))
            .expect("missing linked table segment")
            .cell;
        let parts: Vec<_> = block
            .metadata
            .markdown_segment
            .iter()
            .filter(|segment| segment.cell == cell)
            .map(|segment| {
                let range = &segment.display;
                let row = block.text.row(range.start.row).unwrap();
                let visible = &row[range.start.column..range.end.column];
                assert_eq!(&source[segment.source.clone()], visible);
                format!("{}{visible}", segment.join)
            })
            .collect();
        assert_eq!(parts.concat(), "first and the last words");
        assert_eq!(rendered.link[0].destination, "https://example.com");
        assert!(
            block
                .metadata
                .target
                .iter()
                .any(|target| target.id == rendered.link[0].target)
        );
    }
    Ok(())
}

#[test]
fn formatted_text_preserves_nested_styles_and_literal_stars() -> Result<(), ContractError> {
    let source = r"[**the diff**](https://example.com) \* 3 * 5 and `x*y`";
    let rendered =
        MarkdownRenderer::render(BlockId("inline".into()), source, &WidthProfile::default())?;
    let block = rendered.block;
    assert_eq!(block.text.row(0), Some("the diff * 3 * 5 and x*y"));
    for capture in ["@markup.strong.markdown_inline", "ForgeMarkdownLink"] {
        assert!(
            block.metadata.decoration.iter().any(|span| {
                span.capture == capture && span.range == row_range(0, 0, "the diff".len())
            }),
            "{capture}"
        );
    }
    assert_eq!(
        block.metadata.target[0].range,
        row_range(0, 0, "the diff".len())
    );
    Ok(())
}

#[test]
fn sentence_preview_keeps_styles_on_the_first_sentence() -> Result<(), ContractError> {
    let thought = MarkdownRenderer::styled_sentence(
        BlockId("thought".into()),
        "Checking **the diff** now. Later.",
        &WidthProfile::default(),
    )?
    .expect("missing styled thought");
    assert_eq!(thought.block.text.row(0), Some("Checking the diff now."));
    assert!(thought.block.metadata.decoration.iter().any(|span| {
        span.capture == "@markup.strong.markdown_inline" && span.range == row_range(0, 9, 17)
    }));
    Ok(())
}

#[test]
fn linked_and_plain_fences_keep_their_own_headers_and_source_rows() -> Result<(), ContractError> {
    let source = concat!(
        "```rust src/main.rs#L7-L8\nlet x = 7;\nlet y = 8;\n```\n\n",
        "```lua\nreturn 1\n```",
    );
    let rendered =
        MarkdownRenderer::render(BlockId("fences".into()), source, &WidthProfile::default())?;
    assert_eq!(
        rendered
            .code
            .iter()
            .map(|code| code.language.as_str())
            .collect::<Vec<_>>(),
        ["rust", "lua"]
    );
    for (code, header) in rendered.code.iter().zip(["src/main.rs#L7-L8", "lua"]) {
        assert_eq!(
            rendered.block.text.row(code.row[0].position.row - 1),
            Some(header)
        );
    }
    assert_eq!(rendered.linked_fence[0].source, 6..8);
    assert_eq!(
        rendered.code[0].row[0].position.row,
        rendered.linked_fence[0].first_row
    );
    Ok(())
}

#[test]
fn multiline_math_conversion_rebases_the_following_code_without_losing_source_offsets()
-> Result<(), ContractError> {
    let source = concat!(
        "Inline \\(x + 1\\).\n\n",
        "\\[\na + b\n\\]\n\n",
        "```rust src/main.rs#L7-L8\nlet x = 7;\nlet y = 8;\n```\n\n",
    );
    let rendered =
        MarkdownRenderer::render(BlockId("fences".into()), source, &WidthProfile::default())?;
    assert_eq!(&source[rendered.math[0].source.clone()], r"\(x + 1\)");
    assert_eq!(&source[rendered.math[1].source.clone()], "\\[\na + b\n\\]");
    assert!(rendered.math[1].display);
    let formula = &rendered.math[1];
    let output = HashMap::from([(formula.expression.clone(), "converted\nformula\nart".into())]);
    let converted = MarkdownRenderer::render_with_math(
        BlockId("fences".into()),
        source,
        &WidthProfile::default(),
        &output,
    )?;
    let first_code = &converted.code[0].row[0];
    assert_eq!(
        converted.block.text.row(first_code.position.row),
        Some("let x = 7;")
    );
    assert_eq!(first_code.position.row, converted.linked_fence[0].first_row);
    assert!(converted.block.text.rows().any(|row| row == "converted"));
    assert!(
        converted
            .block
            .metadata
            .markdown_segment
            .iter()
            .any(|segment| {
                segment.source == formula.source
                    && converted.block.text.row(segment.display.start.row) == Some("formula")
            })
    );
    Ok(())
}

#[test]
fn sentence_preview_preserves_punctuation_and_stops_before_later_thoughts() {
    for (summary, first) in [
        (
            "Checking version 2.4. Running tests next.",
            "Checking version 2.4.",
        ),
        (
            "Is the fixture ready? Checking logs.",
            "Is the fixture ready?",
        ),
        (
            "**Wrapping up tests and docs** **Configuring test fixtures**",
            "Wrapping up tests and docs",
        ),
        (
            "Wrapping up tests and docs\n\nConfiguring test fixtures",
            "Wrapping up tests and docs",
        ),
        (
            "Wrapping up tests and docs\nConfiguring test fixtures",
            "Wrapping up tests and docs",
        ),
        (
            "**Inspecting   the\n declaration**",
            "Inspecting the declaration",
        ),
        (
            "Checking the\nremaining fixtures. Then rebuilding.",
            "Checking the remaining fixtures.",
        ),
    ] {
        assert_eq!(
            MarkdownRenderer::sentence_preview(summary).as_deref(),
            Some(first),
            "{summary:?}"
        );
    }
    assert_eq!(MarkdownRenderer::sentence_preview(" \n\t "), None);
}

fn transcript(source: &str) -> RenderedMarkdown {
    MarkdownRenderer::render_transcript(
        BlockId("response".into()),
        source,
        &WidthProfile::default(),
    )
    .unwrap()
}

/// A concealed destination still counts toward the window's `linebreak` measurement, so a
/// web link in source form wrapped its row early. The row holds the label instead, and the
/// destination stays reachable through the link's target.
#[test]
fn web_link_rows_hold_their_label_and_keep_the_destination() {
    let rendered = transcript("Supported (see [Vitest writing tests](https://vitest.dev/guide/)).");
    assert_eq!(
        rendered.block.text.row(0),
        Some("Supported (see Vitest writing tests).")
    );
    assert_eq!(rendered.link.len(), 1);
    assert_eq!(rendered.link[0].destination, "https://vitest.dev/guide/");
    let target = &rendered.block.metadata.target[0];
    assert_eq!(target.id, rendered.link[0].target);
    assert_eq!(
        (target.range.start.column, target.range.end.column),
        (15, 35)
    );
}

/// Keep a link target across unrelated edits but retire it when its destination changes.
#[test]
fn link_target_tracks_the_destination_across_refreshes() {
    let original = transcript("See [the guide](https://example.com/first).");
    let extended = transcript("See [the guide](https://example.com/first). More.");
    let redirected = transcript("See [the guide](https://example.com/second).");
    assert_eq!(original.link[0].target, extended.link[0].target);
    assert_eq!(
        original.block.metadata.target[0].range,
        redirected.block.metadata.target[0].range
    );
    assert_ne!(original.link[0].target, redirected.link[0].target);
}

/// Use the same destination on the file location and each authored code row.
#[test]
fn linked_fence_targets_every_code_row() {
    let rendered =
        transcript("```rust src/example%20file.rs#L42-L44\nfn foo() {\n\n}\n```\n\nAfter.");
    let [link] = rendered.link.as_slice() else {
        panic!("expected one code fence link");
    };
    assert_eq!(link.kind, MarkdownLinkKind::CodeFence);
    assert_eq!(link.destination, "src/example%20file.rs#L42-L44");
    assert_eq!(
        rendered.linked_fence,
        [LinkedCodeFence {
            path: "src/example%20file.rs".into(),
            source: 41..44,
            first_row: 1,
            indent: 0,
            text: "fn foo() {\n\n}\n".into(),
        }]
    );
    for row in [0, 1, 3] {
        assert_eq!(
            rendered.block.target_at(TextPosition { row, column: 0 }),
            Some(&link.target)
        );
    }
    let after = rendered
        .block
        .text
        .rows()
        .position(|row| row == "After.")
        .unwrap();
    assert_eq!(
        rendered.block.target_at(TextPosition {
            row: after,
            column: 0
        }),
        None
    );
}

/// Leave ordinary info strings and malformed file locations as plain code fences.
#[test]
fn only_valid_file_locations_create_fence_targets() {
    for info in [
        "rust",
        "rust linenos",
        "rust src/lib.rs",
        "rust src/lib.rs#L4",
        "rust src/lib.rs#L4-L",
        "rust src/lib.rs#L0-L4",
        "rust src/lib.rs#L4-L3",
        "rust src/lib.rs#L+4-L5",
        "rust src/lib.rs#L4-L+5",
        "rust https://example.com/lib.rs#L4-L5",
        "rust src/lib.rs#L4-L5 linenos",
    ] {
        let rendered = transcript(&format!("```{info}\nfn foo() {{}}\n```"));
        assert!(rendered.link.is_empty(), "{info}");
        assert!(rendered.block.metadata.target.is_empty(), "{info}");
    }
    let rendered = transcript("```rust src/lib.rs#L4-L4\nfn foo() {}\n```");
    assert_eq!(rendered.link.len(), 1);
    assert_eq!(rendered.link[0].destination, "src/lib.rs#L4-L4");
}

#[test]
fn incomplete_fences_defer_file_targets_while_streaming() {
    for source in [
        "```rust src/lib.rs#L4-L4\nfn foo() {}",
        "```rust src/lib.rs#L4-L4\nfn foo() {}\n",
    ] {
        let rendered = transcript(source);
        assert!(rendered.linked_fence.is_empty(), "{source:?}");
    }
}

#[test]
fn streaming_ranges_match_transcript_rows() -> Result<(), ContractError> {
    let width = WidthProfile::default();
    let rows = |source: &str| -> Result<Vec<String>, ContractError> {
        let rendered =
            MarkdownRenderer::render_transcript(BlockId("answer".into()), source, &width)?;
        Ok(rendered
            .block
            .text
            .rows()
            .map(|row| row.to_string())
            .collect())
    };
    for source in [
        "A\n\n```rust\nfn f() {}\n```\n\nMore",
        "```rust\nfn f() {}\n```\nMore",
        "# Title\n\nFirst **strong**\n\nSecond λ\n\n- item\n- item",
    ] {
        let update = MarkdownStream::default().update(source, 0).unwrap();
        let mut actual = Vec::new();
        for range in update.ranges {
            actual.extend(rows(&source[range])?);
        }
        assert_eq!(actual, rows(source)?, "{source}");
    }
    Ok(())
}

#[test]
fn streaming_boundaries_keep_fences_and_containers_intact() {
    let source = "A\n\n```rust\nfn a() {}\n\nfn b() {}\n```\n\nMore";
    let change = MarkdownStream::default().update(source, 0).unwrap();
    assert_eq!(change.ranges.len(), 3);
    assert!(!change.stream.open_fence());
    assert_eq!(&source[change.stream.start()..], "More");
    let extended = format!("{source} prose");
    let next = change.stream.update(&extended, source.len()).unwrap();
    assert_eq!(next.ranges, vec![change.stream.start()..extended.len()]);
    assert!(
        next.stream
            .update(&format!("{extended}\n\n[x]: /doc"), extended.len())
            .is_none()
    );
}

fn fence(info: &str, text: &str) -> SuggestionFence {
    SuggestionFence {
        info: info.to_owned(),
        rows: 0..1,
        indent: 0,
        text: text.to_owned(),
    }
}

fn target() -> SuggestionTarget {
    SuggestionTarget {
        path: "a.lua".to_owned(),
        language: "lua".to_owned(),
        first_line: 3,
        lines: vec!["one".into(), "two".into(), "three".into()],
    }
}

#[test]
fn suggestions_require_one_consistent_source_in_the_current_or_opening_request() {
    let request = "Explain\n\n```lua a%20b.lua#L3-L5\none\ntwo\nthree\n```\n";
    let target = SuggestionTarget::resolve(request, None).expect("one linked fence");
    assert_eq!(target.path, "a b.lua");
    assert_eq!(target.language, "lua");
    assert_eq!(target.first_line, 3);
    assert_eq!(target.lines, ["one", "two", "three"]);
    assert_eq!(
        SuggestionTarget::resolve("follow up", Some(request)),
        Some(target)
    );

    let two = "```lua a.lua#L1-L1\nx\n```\n```lua b.lua#L1-L1\ny\n```";
    assert!(SuggestionTarget::resolve(two, None).is_none());
    assert!(SuggestionTarget::resolve("no fence", None).is_none());
    let mismatched = "```lua a.lua#L3-L5\none\ntwo\n```";
    assert!(SuggestionTarget::resolve(mismatched, None).is_none());
}

#[test]
fn interprets_one_valid_fence() {
    let outcome = interpret(&[fence("suggestion 4-4", "TWO\n")], &target());
    let SuggestionOutcome::Proposed(edit) = outcome else {
        panic!("expected a proposal");
    };
    assert_eq!((edit.start_line, edit.end_line), (4, 4));
    assert_eq!(edit.replacement, ["TWO"]);
    assert_eq!(edit.original.len(), 3);

    let SuggestionOutcome::Proposed(delete) = interpret(&[fence("suggestion 4-4", "")], &target())
    else {
        panic!("expected a proposal");
    };
    assert!(delete.replacement.is_empty());
}

fn render(source: &str) -> RenderedMarkdown {
    MarkdownRenderer::render(BlockId("reply".into()), source, &WidthProfile::default()).unwrap()
}

#[test]
fn linked_diff_addresses_require_a_closed_empty_fence_and_relative_path() {
    let source = "```diff src/a%20b.ts@main..feature/x#L7-L9\n```\n\n```diff file.rs@abc123\n```";
    let rendered = render(source);
    assert_eq!(rendered.linked_diff.len(), 2);
    assert_eq!(rendered.linked_diff[0].path, "src/a b.ts");
    assert_eq!(rendered.linked_diff[0].lines, Some(6..9));
    assert_eq!(rendered.linked_diff[0].base.as_deref(), Some("main"));
    assert_eq!(rendered.linked_diff[0].head, "feature/x");
    assert_eq!(rendered.linked_diff[1].lines, None);
    assert!(rendered.linked_fence.is_empty());
    assert!(SuggestionTarget::resolve(source, None).is_none());
    for invalid in [
        "```diff src/a.ts@main\n",
        "```diff src/a.ts@main\n+ forged\n```",
        "```diff %2e%2e/other@main\n```",
        "```diff a@main#L9-L2\n```",
        "```diff /other@main\n```",
        "```diff a@main#L0-L1\n```",
        "```diff a@main...feature\n```",
        "```diff a@HEAD~2\n```",
        "```diff a#L1-L1\n```",
    ] {
        assert!(render(invalid).linked_diff.is_empty(), "{invalid}");
    }
}

#[test]
fn rejected_fence_keeps_code_and_adds_reason() {
    let source = "```suggestion 3-3\na\n```\n\n```suggestion 4-4\nb\n```\n";
    let mut rendered = render(source);
    assert!(render("```suggestion 3-3\na\n").suggestion_fence.is_empty());
    let before = rendered.block.text.row_count();
    embed_preview(&mut rendered, &target(), |_, _| unreachable!()).unwrap();
    assert!(rendered.suggestion.is_none());
    assert_eq!(rendered.block.text.row_count(), before + 1);
    assert!(
        rendered
            .block
            .text
            .rows()
            .any(|row| row.contains("Forge cannot apply this suggestion"))
    );
}

#[test]
fn rejects_invalid_fences() {
    let target = target();
    assert_eq!(interpret(&[], &target), SuggestionOutcome::Absent);
    for fences in [
        vec![fence("suggestion", "a\n")],
        vec![fence("suggestion 5-4", "a\n")],
        vec![fence("suggestion 2-3", "a\n")],
    ] {
        assert!(matches!(
            interpret(&fences, &target),
            SuggestionOutcome::Rejected { .. }
        ));
    }
}
