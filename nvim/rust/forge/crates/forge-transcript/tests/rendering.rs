use forge_buffer::{
    block::{BlockMetadata, BufferBlock, Decoration, TargetRange, TextPosition, TextRange},
    identity::{BlockId, FoldId, TargetId},
    node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState},
    text::BufferText,
    width::WidthProfile,
};
use forge_exchange::{ExchangeState, checks::CheckRun};
use forge_provider_api::ServiceTier;
use forge_transcript::error::{Context, Result};
use forge_transcript::{
    agent::{AgentModel, AgentResult, aligned_agent_results, totals_label},
    checks::summary::check_summary,
    discussion::answer_thought,
    duration::{duration_label, tool_duration},
    heading::{HeadingDisplay, HeadingFiles, HeadingMeasurements, ToolTally, compose_heading},
    message::{prepare, project},
    nodes::NodeMap,
    tool::ToolOutputView,
    tool_group::ToolGroupSummary,
    transcript::{ToolHeading, TranscriptRenderer},
};

/// Style a prompt from its admitted policy while keeping its semantic marker.
#[test]
fn write_scope_labels_keep_the_prompt_marker() -> Result<()> {
    let profile = WidthProfile::default();
    let renderer = TranscriptRenderer::new(&profile)?;
    for label in [None, Some("r"), Some("rx"), Some("rwx")] {
        let block =
            renderer.prompt_with_access(BlockId("prompt".into()), "Inspect the sources", label)?;
        assert_eq!(block.text.row(0), Some("● Inspect the sources"));
        assert_eq!(
            block.metadata.layout.unwrap().marker.unwrap().capture,
            "ForgeHarnessPrompt"
        );
        let green = matches!(label, Some("r" | "rx"));
        assert_eq!(
            block.metadata.marker_highlight.as_deref(),
            green.then_some("ForgeHarnessReadOnlyPrompt")
        );
        assert_eq!(
            block.metadata.decoration[0].capture,
            if green {
                "ForgeHarnessReadOnlyPrompt"
            } else {
                "ForgeHarnessPrompt"
            }
        );
    }
    Ok(())
}

/// A command that never ran names its tool before the duration column's dash, and a command
/// that ran keeps its duration there.
#[test]
fn a_command_that_never_ran_names_its_tool_before_the_dash() -> Result<()> {
    let profile = WidthProfile::default();
    let heading = |elapsed_ms| -> Result<String> {
        let block = TranscriptRenderer::new(&profile)?.tool_header(
            BlockId("denied:tool".into()),
            TargetId("denied:tool".into()),
            ToolHeading {
                shell: None,
                kind: "command",
                elapsed_ms,
                live_clock: None,
                state: forge_exchange::turn::ToolState::Denied,
                title: "Set-Content -LiteralPath notes/wave.txt -Value 'wave'",
                expanded: true,
            },
        )?;
        Ok(block.text.wire_rows()[0].to_owned())
    };
    assert_eq!(
        heading(None)?,
        "• Shell — Set-Content -LiteralPath notes/wave.txt -Value 'wave'"
    );
    assert_eq!(
        heading(Some(45))?,
        "•  45ms Set-Content -LiteralPath notes/wave.txt -Value 'wave'"
    );
    Ok(())
}

/// Keep skill icons in the marker column and preserve folding for wrapped labels.
#[test]
fn skill_heading_uses_shared_marker_layout() -> Result<()> {
    for columns in [80, 16] {
        let profile = WidthProfile {
            columns,
            ..WidthProfile::default()
        };
        let mut block = TranscriptRenderer::new(&profile)?.literal(
            BlockId("skill-heading".into()),
            "≡ Skill · technical-writing",
            2,
        )?;
        TranscriptRenderer::heading_marker(&mut block, "Normal");
        let layout = block.metadata.layout.as_ref().unwrap();
        assert_eq!(layout.indent, 2);
        assert_eq!(layout.marker.as_ref().unwrap().text, "≡");
        assert_eq!(block.metadata.conceal[0].range.end.column, "≡ ".len());

        TranscriptRenderer::prepare_event(&mut block, 1);
        TranscriptRenderer::resolve_marker(&mut block)?;
        let wrapped = columns == 16;
        assert_eq!(!block.metadata.fold.is_empty(), wrapped);
        let marker = &block
            .metadata
            .layout
            .as_ref()
            .unwrap()
            .marker
            .as_ref()
            .unwrap()
            .text;
        assert_eq!(marker, "≡");
        assert!(block.text.row(0).unwrap().starts_with(marker));
    }
    Ok(())
}

/// Root activity keeps speed and errors while workspace counts belong to their own rows.
#[test]
fn speed_only_workspace_heading_preserves_separators_and_flattens_errors() {
    let measurements = HeadingMeasurements {
        elapsed_ms: None,
        tools: ToolTally::default(),
        tool_duration_ms: None,
        usage: Default::default(),
        output_tokens: Some(60),
        estimated_model_active_ms: 2_000,
        context_before: None,
        context_after: Some(0),
    };
    let heading = compose_heading(
        "◇ 調査".into(),
        &measurements,
        HeadingFiles::None,
        HeadingDisplay::from_settings(None, Some(true)),
        Some("save\nfailed"),
    );
    assert_eq!(heading.text, "◇ 調査 │ 30 tps — save failed");
    assert!(heading.spans.is_empty());
    let hidden = compose_heading(
        "✓ Ran".into(),
        &measurements,
        HeadingFiles::Agent { changed: 1 },
        HeadingDisplay::from_settings(Some(false), Some(true)),
        None,
    );
    assert_eq!(hidden.text, "✓ Ran │ 1 file changed");
}

#[test]
fn saved_result_preserves_speed_and_file_labels_after_the_child_clock() -> Result<()> {
    let measurements = HeadingMeasurements {
        elapsed_ms: Some(2_999),
        tools: Default::default(),
        tool_duration_ms: None,
        usage: Default::default(),
        output_tokens: None,
        estimated_model_active_ms: 0,
        context_before: None,
        context_after: None,
    };
    let child = AgentResult {
        state: ExchangeState::Complete,
        name: "explorer",
        number: 1,
        model: Some(AgentModel::Saved {
            model: "model",
            tier: ServiceTier::Ultrafast,
        }),
        changed_files: Some(1),
        error: None,
    };
    let row = child.row(
        &measurements,
        HeadingDisplay::from_settings(Some(false), None),
    );
    let width = WidthProfile::default();
    let labels = aligned_agent_results(&[row], forge_buffer::width::LayoutWidth::from(&width))?;
    assert_eq!(labels, ["✓ 2s · #1 explorer · 󱐋 model · 1 file changed"]);
    Ok(())
}

#[test]
fn agent_result_rows_align_duration_number_and_tool_columns() -> Result<()> {
    let width = WidthProfile::default();
    let display = HeadingDisplay::from_settings(Some(false), None);
    let measurements = |elapsed_ms, successful, total, tool_duration_ms| HeadingMeasurements {
        elapsed_ms: Some(elapsed_ms),
        tools: ToolTally {
            successful,
            denied: 0,
            total,
        },
        tool_duration_ms: Some(tool_duration_ms),
        usage: Default::default(),
        output_tokens: None,
        estimated_model_active_ms: 0,
        context_before: None,
        context_after: None,
    };
    let rows = [
        AgentResult {
            state: ExchangeState::Complete,
            name: "code-writer-1",
            number: 1,
            model: Some(AgentModel::Saved {
                model: "gpt-6-luna",
                tier: ServiceTier::Fast,
            }),
            changed_files: Some(9),
            error: None,
        }
        .row(&measurements(670_000, 58, 61, 27_000), display),
        AgentResult {
            state: ExchangeState::Complete,
            name: "code-writer-10",
            number: 10,
            model: Some(AgentModel::Saved {
                model: "gpt-6-luna",
                tier: ServiceTier::Fast,
            }),
            changed_files: Some(5),
            error: None,
        }
        .row(&measurements(37_000, 5, 5, 1_000), display),
    ];
    assert_eq!(
        aligned_agent_results(&rows, forge_buffer::width::LayoutWidth::from(&width))?,
        [
            "✓ 11.1m ·  #1 code-writer · 󱐌 gpt-6-luna · 58/61 tools · 27s · 9 files changed",
            "✓   37s · #10 code-writer · 󱐌 gpt-6-luna ·   5/5 tools ·  1s · 5 files changed",
        ]
    );
    Ok(())
}

#[test]
fn agent_totals_heading_uses_exchange_metrics_and_display_preferences() {
    let totals = forge_exchange::agent::AgentTotals {
        agent_completed_count: Some(16),
        agent_failed_count: Some(0),
        agent_cancelled_count: Some(0),
        agent_interrupted_count: Some(0),
        agent_elapsed_ms: Some(1_092_000),
        agent_tool_count: Some(1_376),
        agent_tool_success_count: Some(1_238),
        agent_tool_denial_count: Some(11),
        agent_tool_duration_ms: Some(564_000),
        agent_token_input_count: Some(482_000),
        agent_token_cached_input_count: Some(418_000),
        agent_token_output_count: Some(96_000),
        agent_file_changed_count: Some(84),
    };
    assert_eq!(
        totals_label(&totals, 0, HeadingDisplay::from_settings(Some(true), None)),
        "Agents · 16/16 completed · 18.2m │ 84 files changed │ 1238/1376 tools · 11 denied · 9.4m │ 482.0k (87% cached) → 96.0k"
    );
    assert_eq!(
        totals_label(&totals, 2, HeadingDisplay::from_settings(Some(false), None)),
        "Agents · 16 completed · 2 running · 18.2m │ 84 files changed │ 1238/1376 tools · 11 denied · 9.4m"
    );
}

#[test]
fn answer_thought_keeps_markdown_styling() -> Result<()> {
    let thought = answer_thought("question", Some("Checking **界** now. More work follows."))?
        .context("missing thought block")?;
    let row = "Checking 界 now.";
    assert_eq!(thought.id, BlockId("question:thought".into()));
    assert_eq!(thought.text.wire_rows(), [row]);
    assert_eq!(
        thought.metadata.thought,
        [TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: 0,
                column: row.len(),
            },
        }]
    );
    assert!(thought.metadata.decoration.iter().any(|decoration| {
        decoration.capture == "@markup.strong.markdown_inline"
            && &row[decoration.range.start.column..decoration.range.end.column] == "界"
    }));

    assert!(answer_thought("question", None)?.is_none());
    Ok(())
}

#[test]
fn row_append_patch_matches_editor_recording() -> Result<()> {
    use forge_buffer::document::BufferDocument;
    use forge_buffer::identity::{DocumentId, DocumentRevision};
    use forge_buffer::patch::apply_reference;

    let original = BufferBlock {
        id: BlockId("message".into()),
        text: BufferText::from_rows(["λ"])?,
        metadata: Default::default(),
    };
    let mut next = original.clone();
    next.text = original
        .text
        .append_to_last_row(BufferText::from_rows(["🦀", "next"])?)?;
    let identity = DocumentId("row-append".into());
    let mut document = BufferDocument::new(identity.clone(), vec![original])?;
    let patch = document
        .edit(0..1, vec![next])?
        .expect("message text changed");
    assert_eq!(
        apply_reference(&identity, DocumentRevision(0), &["λ".into()], &patch)?,
        ["λ🦀", "next"]
    );
    forge_test_support::protocol::assert_matches_recording(
        "buffer-row-append.json",
        &patch.text_edit,
    );
    Ok(())
}

#[test]
fn mapped_markdown_matches_editor_recording() -> Result<()> {
    let width = WidthProfile {
        columns: 15,
        ..WidthProfile::default()
    };
    let block = TranscriptRenderer::new(&width)?
        .response(
            BlockId("mapped-table".into()),
            "| A | B |\n| --- | --- |\n| red | one two |",
        )?
        .block;
    forge_test_support::protocol::assert_matches_recording("mapped-markdown.json", &block);
    Ok(())
}

#[test]
fn signed_response_respects_fences_order_and_wrapping() -> Result<()> {
    let width = WidthProfile {
        columns: 12,
        ..Default::default()
    };
    let renderer = TranscriptRenderer::new(&width)?;
    for (language, body, expected) in [
        (
            "diff",
            "--- a\n+++ b\n+ new\n+ extra\n- old",
            &["+ new", "- old"][..],
        ),
        ("text", "+ only", &["+ only"][..]),
        (
            "diff:typescript",
            "@@ -1 +1 @@\n - context\n- old\n+ new",
            &["- old", "+ new"][..],
        ),
        ("diff", "- only", &["- only"][..]),
        (
            "diff",
            "- 123456789012\n+ 123456789012",
            &["- 123456789012"][..],
        ),
        ("rust", "- old\n+ new", &["rust", "Title", "Context"][..]),
    ] {
        let reply = format!("```{language}\nTitle\nContext\n{body}\n```");
        let mut source = renderer.response(BlockId("answer".into()), &reply)?.block;
        let node = NodeState::new(
            FoldId("answer".into()),
            NodeKind::Message,
            NodeDisplay::Preview,
        );
        source.metadata.node = Some(node.clone());
        prepare(&mut source, &width)?;
        let preview = project(&source, &node, None)?;
        preview.validate()?;
        assert_eq!(preview.text.wire_rows(), expected, "{reply}");
    }
    Ok(())
}

#[test]
fn signed_response_screen_recording() -> Result<()> {
    let width = WidthProfile::default();
    let mut source = TranscriptRenderer::new(&width)?.response(
        BlockId("response".into()),
        "```diff\nComparison\n\n  start\n-     _proxy.updateFileProvider\n+     this.reload\n  finish\n```",
    )?.block;
    let mut node = NodeState::new(
        FoldId("response".into()),
        NodeKind::Message,
        NodeDisplay::Preview,
    );
    node.lifecycle = NodeLifecycle::Settled;
    source.metadata.node = Some(node.clone());
    prepare(&mut source, &width)?;
    let folded = project(&source, &node, Some(false))?;
    let expanded = project(&source, &node, Some(true))?;
    folded.validate()?;
    expanded.validate()?;
    forge_test_support::protocol::assert_matches_recording(
        "signed-response.json",
        &[folded, expanded],
    );
    Ok(())
}

#[test]
fn message_preview_trims_blank_response_rows() -> Result<()> {
    let width = WidthProfile::default();
    let renderer = TranscriptRenderer::new(&width)?;
    for (text, expected) in [
        ("First\nSecond\n\nFourth", &["First", "Second"][..]),
        ("First\n\n   \nFourth", &["First"][..]),
        ("First\n\nThird\nFourth", &["First", "", "Third"][..]),
        (
            "First\nSecond\nThird\nFourth",
            &["First", "Second", "Third"][..],
        ),
        ("\n\n\nFourth", &[""][..]),
    ] {
        let mut source = renderer.response(BlockId("response".into()), text)?.block;
        let mut node = NodeState::new(
            FoldId("response".into()),
            NodeKind::Message,
            NodeDisplay::Full,
        );
        node.lifecycle = NodeLifecycle::Live;
        source.metadata.node = Some(node.clone());
        prepare(&mut source, &width)?;
        let preview = project(&source, &node, Some(false))?;
        preview.validate()?;
        assert_eq!(preview.text.wire_rows(), expected, "{text:?}");
        let preview_node = preview.metadata.node.context("preview node is missing")?;
        assert_eq!(preview_node.loaded_rows, expected.len());
        assert!(preview_node.more);
        let expanded = project(&source, &node, Some(true))?;
        assert_eq!(expanded.text, source.text);
    }
    Ok(())
}

#[test]
fn prompt_preview_joins_lines_only_while_closed() -> Result<()> {
    let width = WidthProfile::default();
    let renderer = TranscriptRenderer::new(&width)?;
    let mut prompt = renderer.prompt(BlockId("prompt".into()), "First  \n  Second\n\nFourth")?;
    prepare(&mut prompt, &width)?;
    let node = prompt
        .metadata
        .node
        .as_ref()
        .context("prompt node is missing")?;
    let preview = project(&prompt, node, None)?;
    preview.validate()?;
    assert_eq!(preview.text.wire_rows(), ["● First Second Fourth"]);
    let expanded = project(&prompt, node, Some(true))?;
    expanded.validate()?;
    assert_eq!(
        expanded.text.wire_rows(),
        ["● First  ", "  Second", "", "Fourth"]
    );
    Ok(())
}

#[test]
fn prompt_preview_replaces_blocks_only_when_folded() -> Result<()> {
    let width = WidthProfile::default();
    let renderer = TranscriptRenderer::new(&width)?;
    let text = "Check\n````lua\n```\n> inside\n````\nagainst\n> one\n>\n> two\n\nthen\n~~~\ncode\n~~~\nplease";
    let mut prompt = renderer.prompt(BlockId("prompt".into()), text)?;
    prepare(&mut prompt, &width)?;
    let node = prompt.metadata.node.as_ref().context("missing prompt")?;
    let preview = project(&prompt, node, None)?;
    preview.validate()?;
    assert_eq!(
        preview.text.wire_rows(),
        ["● Check <lua> against <quote> then <code> please"]
    );
    let expanded = project(&prompt, node, Some(true))?;
    assert_eq!(expanded.text.wire_rows().join("\n"), format!("● {text}"));
    Ok(())
}

#[test]
fn expanded_opening_keeps_the_folded_prompt_for_scrolling() -> Result<()> {
    let width = WidthProfile::default();
    let mut prompt = TranscriptRenderer::new(&width)?.prompt_with_access(
        BlockId("42:prompt".into()),
        "Compare [Image #1]\n```rust src/lib.rs#L1-L1\nexample\n```\n> notes",
        Some("rx"),
    )?;
    prompt.metadata.transcript_exchange = Some("42".into());
    prepare(&mut prompt, &width)?;
    let node = prompt.metadata.node.as_ref().context("missing prompt")?;
    let expanded = project(&prompt, node, Some(true))?;
    expanded.validate()?;
    assert_eq!(expanded.text, prompt.text);
    assert_eq!(
        expanded.metadata.prompt_preview.as_deref(),
        Some("● Compare [Image #1] <lib.rs> <quote>")
    );
    forge_test_support::protocol::assert_matches_recording("expanded-prompt.json", &expanded);
    Ok(())
}

#[test]
fn prompt_preview_measures_the_filename_before_clipping() -> Result<()> {
    let width = WidthProfile {
        columns: 16,
        ..WidthProfile::default()
    };
    let renderer = TranscriptRenderer::new(&width)?;
    let text = "```rust src/lib.rs#L2-L3\nexample\n```\n> quoted text that wraps\n\nmore";
    let mut prompt = renderer.prompt(BlockId("prompt".into()), text)?;
    prepare(&mut prompt, &width)?;
    let node = prompt.metadata.node.as_ref().context("missing prompt")?;
    let preview = project(&prompt, node, None)?;
    preview.validate()?;
    assert_eq!(preview.text.wire_rows(), ["● <lib.rs> <quote>"]);
    let mut quote = renderer.prompt(
        BlockId("quote".into()),
        "> This one line wraps across the window",
    )?;
    prepare(&mut quote, &width)?;
    let node = quote.metadata.node.as_ref().context("missing quote")?;
    assert_eq!(project(&quote, node, None)?.text.wire_rows(), ["● <quote>"]);
    Ok(())
}

#[test]
fn prompt_preview_respects_display_width_without_splitting_source_lines() -> Result<()> {
    let width = WidthProfile {
        columns: 10,
        ..WidthProfile::default()
    };
    let renderer = TranscriptRenderer::new(&width)?;
    for text in ["界界\nhello world", "界界 hello world"] {
        let mut prompt = renderer.unconfirmed_prompt(BlockId("steer".into()), text)?;
        prepare(&mut prompt, &width)?;
        let node = prompt.metadata.node.as_ref().context("missing prompt")?;
        let preview = project(&prompt, node, None)?;
        preview.validate()?;
        assert_eq!(preview.text.row_count(), 1);
        assert_eq!(preview.text.row(0).unwrap().trim_end(), "● 界界");
        let expanded = project(&prompt, node, Some(true))?;
        assert_eq!(expanded.text.wire_rows().join("\n"), format!("● {text}"));
    }
    Ok(())
}

fn annotated_message() -> Result<(BufferBlock, NodeState)> {
    use forge_buffer::block::{Gutter, MarkdownSegment, SourceOverlay, TextChunk};

    let width = WidthProfile::default();
    let mut source = TranscriptRenderer::new(&width)?
        .response(
            BlockId("annotation-preview".into()),
            "first\nsecond\nthird\nfourth",
        )?
        .block;
    let id = FoldId("annotation-preview".into());
    let mut node = NodeState::new(id, NodeKind::Message, NodeDisplay::Preview);
    node.generation = 7;
    source.metadata.node = Some(node.clone());
    prepare(&mut source, &width)?;
    let point = |row, column| TextPosition { row, column };
    let crossing = TextRange {
        start: point(2, 0),
        end: point(3, 1),
    };
    let hidden = TextRange {
        start: point(3, 0),
        end: point(3, 1),
    };
    let segment = |display, source| MarkdownSegment {
        display,
        source,
        cell: Some(13),
        join: " ".into(),
    };
    source.metadata.markdown_segment = vec![
        segment(
            TextRange {
                start: point(2, 0),
                end: point(2, 5),
            },
            13..18,
        ),
        segment(hidden.clone(), 19..20),
    ];
    for (name, capture, range) in [
        ("crossing", "Visible", crossing),
        ("hidden", "Hidden", hidden.clone()),
    ] {
        source.metadata.target.push(TargetRange {
            id: TargetId(name.into()),
            range: range.clone(),
        });
        source.metadata.visible_decoration.push(Decoration {
            range,
            capture: capture.into(),
            priority: 10,
        });
    }
    let overlay = |range| SourceOverlay {
        range,
        text: "hint".into(),
        capture: "Hint".into(),
        priority: 10,
    };
    source.metadata.source_overlay = vec![
        overlay(TextRange {
            start: point(0, 0),
            end: point(0, 1),
        }),
        overlay(hidden),
    ];
    let gutter = |position| Gutter {
        position,
        placement: Default::default(),
        chunk: vec![TextChunk {
            text: "hint".into(),
            capture: "Hint".into(),
        }],
        priority: 10,
    };
    source.metadata.gutter = vec![gutter(point(1, 0)), gutter(point(3, 0))];
    Ok((source, node))
}

#[test]
fn message_preview_clips_annotations_and_retains_node_identity() -> Result<()> {
    let (source, node) = annotated_message()?;
    let boundary = TextPosition { row: 3, column: 0 };
    let preview = project(&source, &node, Some(false))?;
    preview.validate()?;
    assert_eq!(preview.metadata.target.len(), 1);
    assert_eq!(preview.metadata.target[0].id, TargetId("crossing".into()));
    assert_eq!(preview.metadata.target[0].range.end, boundary);
    assert_eq!(preview.metadata.visible_decoration.len(), 1);
    assert_eq!(preview.metadata.visible_decoration[0].range.end, boundary);
    assert_eq!(
        preview.metadata.source_overlay,
        source.metadata.source_overlay[..1]
    );
    assert_eq!(preview.metadata.gutter, source.metadata.gutter[..1]);
    assert_eq!(
        preview.metadata.markdown_segment,
        source.metadata.markdown_segment[..1]
    );
    assert_eq!(preview.metadata.fold[0].end.position, boundary);
    let projected_node = preview.metadata.node.unwrap();
    assert_eq!(projected_node.id, node.id);
    assert_eq!(projected_node.generation, 7);
    assert_eq!(projected_node.loaded_rows, 3);
    Ok(())
}

#[test]
fn expanding_a_preview_restores_annotations_without_clipping_the_source() -> Result<()> {
    let (source, node) = annotated_message()?;
    let crossing = source.metadata.target[0].range.clone();
    let preview = project(&source, &node, Some(false))?;
    assert_ne!(preview.metadata.target[0].range, crossing);
    let expanded = project(&source, &node, Some(true))?;
    expanded.validate()?;
    assert_eq!(expanded.metadata.target, source.metadata.target);
    assert_eq!(
        expanded.metadata.source_overlay,
        source.metadata.source_overlay
    );
    assert_eq!(
        expanded.metadata.markdown_segment,
        source.metadata.markdown_segment
    );
    assert_eq!(source.metadata.target[0].range, crossing);
    Ok(())
}

fn block(kind: NodeKind, lifecycle: NodeLifecycle) -> forge_transcript::error::Result<BufferBlock> {
    let mut node = NodeState::new(FoldId("node".into()), kind, NodeDisplay::Heading);
    node.lifecycle = lifecycle;
    Ok(BufferBlock {
        id: BlockId("node".into()),
        text: BufferText::from_rows(["▸ Tools · 1/1"])?,
        metadata: BlockMetadata {
            node: Some(node),
            ..Default::default()
        },
    })
}

/// A Tools group the reader opened while it ran stays open when it settles.
///
/// Settling used to clear the choice for Tools groups as it does for live commentary, so a
/// group opened just before its calls finished folded again about a tenth of a second later.
#[test]
fn settling_keeps_an_opened_tools_group_open_and_clears_live_commentary()
-> forge_transcript::error::Result<()> {
    for (kind, kept) in [(NodeKind::ToolGroup, true), (NodeKind::Thought, false)] {
        let mut nodes = NodeMap::default();
        nodes.register(&block(kind, NodeLifecycle::Live)?)?;
        nodes.choice.insert("node".into(), true);
        nodes.register(&block(kind, NodeLifecycle::Settled)?)?;
        assert_eq!(
            nodes.choice.get("node").copied() == Some(true),
            kept,
            "{kind:?}"
        );
    }
    Ok(())
}

/// A planned test that is missing is the only cause the heading names: a present planned
/// test without a result is not reported as "not run", whether or not any check executed.
#[test]
fn a_missing_planned_test_is_the_only_named_gate_failure() {
    use forge_checks::{CheckCategory, CheckPurpose, CheckSelection, CheckState};
    use forge_exchange::{
        checks::model::CheckCommand,
        test_support::{check_run, command_check},
        timeline::TimelineOwner,
    };
    let command = |id: &str, category, state| {
        let mut command = command_check(id);
        command.state = state;
        command.command = "fixture".into();
        if state != CheckState::Skipped {
            command.started_at_ms = Some(1);
            command.completed_at_ms = Some(2);
        }
        command.context = Some(CheckCommand {
            purpose: CheckPurpose::Verify,
            definition_id: id.into(),
            name: id.into(),
            area: ".".into(),
            reason: "selected".into(),
            matched_files: Vec::new(),
            category,
            directory: ".".into(),
            selection: CheckSelection::All,
            resolved: None,
            depends_on: Vec::new(),
            outcome: None,
            preparation: None,
            operation: None,
            invocation: None,
        });
        command
    };
    let run = |state| -> CheckRun {
        let mut run = check_run("plan-run", "session", "exchange", 10);
        run.owner = Box::new(TimelineOwner::session("session"));
        run.revision = 1;
        run.environment_digest = "test".into();
        run.completed_at_ms = Some(20);
        run.state = CheckState::Failed;
        run.commands = vec![
            command("typecheck", CheckCategory::TypeCheck, state),
            command("lint", CheckCategory::Lint, state),
        ];
        run.planned_tests = Some(
            forge_exchange::checks::PlannedTestExecution::resolved_fixture(&[
                "new_case",
                "reused_case",
            ]),
        );
        run
    };
    for state in [CheckState::Skipped, CheckState::Passed] {
        let summary = check_summary(&run(state));
        assert!(
            summary.starts_with("failed · planned test modified_case"),
            "{summary}"
        );
        if state == CheckState::Passed {
            assert!(summary.ends_with("2 runs · 2/2 checks passed"), "{summary}");
        }
        assert!(!summary.contains("not run"), "{summary}");
        assert!(!summary.contains("new_case"), "{summary}");
    }
}

/// Tool rows and headings agree on either side of each second boundary.
#[test]
fn tool_rows_and_headings_show_completed_seconds() {
    for (milliseconds, row) in [
        (0, "  0ms"),
        (92, " 92ms"),
        (999, "999ms"),
        (1_000, "   1s"),
        (1_999, "   1s"),
        (2_000, "   2s"),
        (14_300, "  14s"),
        (59_999, "  59s"),
        (60_000, "   1m"),
        (90_000, " 1.5m"),
        (150_000, " 2.5m"),
        (3_599_999, "59.9m"),
        (3_600_000, "   1h"),
    ] {
        assert_eq!(tool_duration(Some(milliseconds)), row);
        assert_eq!(duration_label(milliseconds), row.trim());
    }
    assert_eq!(tool_duration(None), "    —");
}

#[test]
fn append_preserves_fragmented_ansi_partial_rows_and_trailing_blanks() {
    let mut output = ToolOutputView::new(forge_transcript::identity::DisplayId::live(0), "");
    for chunk in [
        "\u{1b}[3",
        "1mλ",
        "\r",
        "\n\n",
        "tail",
        " continued\u{1b}[",
        "0m\n\n",
    ] {
        output.append(chunk).unwrap();
    }
    assert_eq!(
        output.preview(false).unwrap().row,
        vec!["λ", "", "tail continued"]
    );
    assert_eq!(output.preview(false).unwrap().total_rows, 3);
    output.append("last").unwrap();
    assert_eq!(
        output.preview(true).unwrap().row,
        vec!["λ", "", "tail continued", "", "last"]
    );
    assert_eq!(output.preview(false).unwrap().hidden_rows, 1);
}

/// Render a group's tool count and occupied execution time without counting overlaps twice.
fn tool_group_label<'tool>(
    calls: impl IntoIterator<Item = &'tool forge_exchange::turn::ToolCall>,
    now: forge_exchange::turn::ToolInstant,
) -> String {
    let mut summary = ToolGroupSummary::new(&forge_exchange::ThoughtGroup {
        call: Vec::new(),
        current: true,
        live: true,
    });
    for call in calls {
        summary.append(call);
    }
    summary.label(now)
}

/// A call that never executed shows no duration on its row or in its group, on every
/// provider.
///
/// Codex announces a command as running before it asks to run it, so a denied Codex call
/// carried an interval (`0.1s`) while the same denial on Claude Code, which never starts the
/// call, showed `—`.
#[test]
fn denied_calls_have_no_duration() {
    use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};
    let denied = ToolCall::projection(
        "denied".into(),
        "command".into(),
        "sleep 4sec".into(),
        ToolState::Denied,
        Some(0),
        Some(92),
    );

    assert_eq!(
        tool_group_label([&denied], ToolInstant::wall(1_000)),
        "▸ Tools · 0/1 · (1 denied)",
    );
}

/// Count concurrent and sequential tool intervals without charging overlaps or idle gaps.
#[test]
fn tool_group_duration_counts_occupied_time_once() {
    use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};

    for (intervals, expected) in [
        (vec![(0, 1_000), (0, 2_000), (0, 3_000)], "3s"),
        (vec![(0, 1_000), (1_000, 2_000), (2_000, 3_000)], "3s"),
        (vec![(0, 1_000), (3_000, 4_000)], "2s"),
        (vec![(2_000, 4_000), (0, 3_000), (1_000, 2_000)], "4s"),
    ] {
        let calls: Vec<_> = intervals
            .into_iter()
            .enumerate()
            .map(|(id, (start, end))| {
                ToolCall::projection(
                    id.to_string(),
                    "command".into(),
                    "Inspect".into(),
                    ToolState::Completed,
                    Some(start),
                    Some(end),
                )
            })
            .collect();
        assert_eq!(
            tool_group_label(&calls, ToolInstant::wall(10_000),),
            format!("▸ Tools · {0}/{0} · {expected}", calls.len()),
        );
    }
}

/// Freeze completed intervals and measure live overlap on the approval-paused clock.
#[test]
fn tool_group_duration_uses_active_clock_for_live_and_completed_calls() {
    use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};

    let mut completed = ToolCall::projection(
        "completed".into(),
        "command".into(),
        "Inspect".into(),
        ToolState::Completed,
        Some(1_000),
        Some(10_000),
    );
    completed.started_active_ms = Some(0);
    completed.completed_active_ms = Some(1_000);
    let mut running = ToolCall::projection(
        "running".into(),
        "command".into(),
        "Inspect".into(),
        ToolState::Running,
        Some(1_500),
        None,
    );
    running.started_active_ms = Some(500);
    let calls = [completed, running];
    assert_eq!(
        tool_group_label(
            &calls,
            ToolInstant {
                wall_ms: 20_000,
                active_ms: Some(2_000),
            },
        ),
        "▸ Tools · 1/2 · 2s",
    );
}

/// Use one wall clock for mixed records without adding failure labels.
#[test]
fn tool_group_duration_handles_wall_fallback_and_missing_endpoints() {
    use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};

    let mut active = ToolCall::projection(
        "active".into(),
        "command".into(),
        "Inspect".into(),
        ToolState::Completed,
        Some(1_000),
        Some(3_000),
    );
    active.started_active_ms = Some(0);
    active.completed_active_ms = Some(100);
    let wall = ToolCall::projection(
        "wall".into(),
        "command".into(),
        "Inspect".into(),
        ToolState::Failed,
        Some(2_000),
        Some(4_000),
    );
    let mut calls = [active, wall];
    let now = ToolInstant {
        wall_ms: 10_000,
        active_ms: Some(5_000),
    };
    assert_eq!(tool_group_label(&calls, now), "▸ Tools · 1/2 · 3s",);
    calls[1].started_at_ms = None;
    assert_eq!(tool_group_label(&calls, now), "▸ Tools · 1/2 · 100ms",);
}

#[test]
fn running_tool_and_group_headings_emit_live_clocks_and_reserve_title_headroom() -> Result<()> {
    use forge_exchange::turn::{ToolCall, ToolInstant, ToolState};

    let profile = WidthProfile {
        columns: 40,
        ..WidthProfile::default()
    };
    let running = ToolCall::projection(
        "cmd".into(),
        "command".into(),
        "cargo nextest run --package forge-harness --lib buffer::session".into(),
        ToolState::Running,
        Some(1_000),
        None,
    );
    let instant = ToolInstant::wall(6_000);
    let heading = ToolHeading::of(&running, instant, false).with_live_clock(6_000, true);
    let block = TranscriptRenderer::new(&profile)?.tool_header(
        BlockId("cmd:tool".into()),
        TargetId("cmd:tool".into()),
        heading,
    )?;
    let row = block.text.wire_rows()[0];
    assert!(row.starts_with("• cargo "), "{row}");
    assert!(!row.contains("5s"), "{row}");
    assert!(profile.cells(row, 0)? <= profile.columns - 7, "{row}");
    assert_eq!(block.metadata.clocks.len(), 1);
    let clock = &block.metadata.clocks[0];
    assert_eq!(clock.row, 0);
    assert_eq!(clock.column, "• ".len());
    assert_eq!(clock.started_at_ms, Some(6_000));
    assert_eq!(clock.base_elapsed_ms, 5_000);
    assert_eq!(clock.width, Some(5));
    assert_eq!(clock.suffix, " ");
    assert!(
        block.metadata.decoration.iter().any(|span| {
            span.capture == "ForgeHarnessCommand"
                && &row[span.range.start.column..span.range.end.column] == "cargo"
        }),
        "{:#?}",
        block.metadata.decoration
    );

    let settled = ToolCall::projection(
        "cmd".into(),
        "command".into(),
        "cargo nextest run".into(),
        ToolState::Completed,
        Some(1_000),
        Some(6_000),
    );
    let settled_block = TranscriptRenderer::new(&profile)?.tool_header(
        BlockId("cmd:tool".into()),
        TargetId("cmd:tool".into()),
        ToolHeading::of(&settled, instant, false).with_live_clock(6_000, true),
    )?;
    assert_eq!(settled_block.text.wire_rows()[0], "•    5s cargo nextest run");
    assert!(settled_block.metadata.clocks.is_empty());

    let mut summary = ToolGroupSummary::new(&forge_exchange::ThoughtGroup {
        call: Vec::new(),
        live: true,
        current: true,
    });
    summary.append(&running);
    let (label, live) = summary.label_and_clock(instant, true);
    assert_eq!(label, "▸ Tools · 0/1");
    assert_eq!(live, Some((6_000, 5_000)));
    let (paused_label, paused_live) = summary.label_and_clock(instant, false);
    assert_eq!(paused_label, "▸ Tools · 0/1 · 5s");
    assert_eq!(paused_live, None);
    Ok(())
}
