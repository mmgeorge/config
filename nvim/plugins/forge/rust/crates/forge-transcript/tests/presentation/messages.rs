use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};
use forge_buffer::width::WidthProfile;
use forge_transcript::error::{Context, Result};
use forge_transcript::message::{MarkdownRole, TailEdit, replace, replace_suffix};
use forge_transcript::source_excerpt::{ExcerptCache, MessageBlock};

/// The full render is independent of the incremental append and suffix paths.
fn render_message(previous: &BufferBlock, source: &str, width: &WidthProfile) -> Result<MessageBlock> {
    let mut rendered = ExcerptCache::default().render(
        &previous.id.0,
        source,
        MarkdownRole::Response,
        width.into(),
        2,
        None,
    )?;
    replace(previous, &mut rendered.block, width)?;
    Ok(rendered)
}

struct LiveMessage {
    template: BufferBlock,
}

impl LiveMessage {
    fn new(width: &WidthProfile, id: &str) -> Result<Self> {
        let mut template =
            forge_transcript::blocks::response(width, BlockId(id.into()), "template", None)?
                .block;
        let mut node = NodeState::new(
            FoldId(template.id.0.clone()),
            NodeKind::Message,
            NodeDisplay::Full,
        );
        node.lifecycle = NodeLifecycle::Live;
        template.metadata.node = Some(node);
        Ok(Self { template })
    }
}

#[test]
fn wrapped_preview_matches_full_render_across_fragmented_appends() -> Result<()> {
    let width = WidthProfile {
        columns: 24,
        ..WidthProfile::default()
    };
    let message = LiveMessage::new(&width, "unicode-fold")?;
    let ascii = &[" continuing", "embedded", " with spaces", " λ", " ending"][..];
    let unicode = &["👩", "\u{200d}", "💻", "❤", "\u{fe0f}", "\t終"][..];
    for (mut text, fragments) in [
        ("wrapped word ".repeat(18), ascii),
        (format!("Word {}", "a".repeat(130)), ascii),
        ("東京の語を含む繰り返し ".repeat(24), unicode),
        ("界".repeat(180), unicode),
    ] {
        let initial = render_message(&message.template, &text, &width)?;
        let mut block = initial.block;
        let mut tail = initial.tail.context("wrapped message has no tail")?;
        let start = block.metadata.fold[0].start;
        assert_eq!(start.row, 0);
        assert!(start.column > 0);
        for &delta in fragments {
            let offset = text.len();
            text.push_str(delta);
            let TailEdit::Replace(next) = tail.append(&block, &text, offset, &width)? else {
                panic!("source-preserving tail must append");
            };
            assert_eq!(next.metadata.fold[0].start, start);
            let fresh = render_message(&block, &text, &width)?;
            assert_eq!(*next, fresh.block);
            block = *next;
        }
    }
    Ok(())
}

enum Update {
    Append,
    Suffix,
    Reparse,
    Unchanged,
}

fn update_message(
    rendered: &mut MessageBlock,
    offset: usize,
    authored: &str,
    width: &WidthProfile,
) -> Result<Update> {
    if let Some(tail) = &mut rendered.tail {
        match tail.append(&rendered.block, authored, offset, width)? {
            TailEdit::Replace(block) => {
                rendered.block = *block;
                return Ok(Update::Append);
            }
            TailEdit::Unchanged => return Ok(Update::Unchanged),
            TailEdit::Reparse => {}
        }
        if let Some((suffix, tail)) =
            tail.resolve_source(&rendered.block, authored, offset, width)?
            && let Some((block, links)) = replace_suffix(&rendered.block, suffix, width)?
        {
            rendered.block = block;
            rendered.tail = Some(tail);
            rendered
                .link
                .retain(|old| !links.iter().any(|new| new.target == old.target));
            rendered.link.extend(links);
            return Ok(Update::Suffix);
        }
    }
    *rendered = render_message(&rendered.block, authored, width)?;
    Ok(Update::Reparse)
}

fn assert_rendered_message(
    rendered: &MessageBlock,
    fresh: &MessageBlock,
    source: &str,
    width: &WidthProfile,
) -> Result<()> {
    assert_eq!(
        rendered.block, fresh.block,
        "columns={}, source={source:?}",
        width.columns
    );
    for target in &fresh.block.metadata.target {
        assert!(
            rendered.link.iter().any(|link| link.target == target.id),
            "missing target {}",
            target.id.0
        );
    }
    for link in &fresh.link {
        assert!(
            rendered
                .link
                .iter()
                .any(|current| current.target == link.target
                    && current.destination == link.destination),
            "lost destination for {:?}",
            link.target
        );
    }
    rendered.block.validate()?;
    Ok(())
}

#[test]
fn streamed_message_tail_matches_full_markdown_render() -> Result<()> {
    let fragments = [
        "Starting",
        " with ordinary prose",
        "\n\n**the diff",
        "** and \\*",
        "\n\n| A | B |",
        "\n| --- | ---: |",
        "\n| two long cells wrap | [reference][ref] and more text |",
        "\n| more than before | last |",
        "\n\n[ref]: https://example.com/",
        concat!("\n\n````rust\n", r#"let text = "[literal] *";"#, "\n"),
        "``",
        "``\n\nInline \\(x",
        " + 1\\)",
    ];
    for columns in [28, 80] {
        let width = WidthProfile {
            columns,
            ..WidthProfile::default()
        };
        let message = LiveMessage::new(&width, "response-tail")?;
        let mut authored = String::new();
        let mut rendered = render_message(&message.template, &authored, &width)?;
        let mut append_count = 0;
        let mut suffix_count = 0;

        for fragment in fragments {
            let offset = authored.len();
            authored.push_str(fragment);
            let fresh = render_message(&message.template, &authored, &width)?;
            match update_message(&mut rendered, offset, &authored, &width)? {
                Update::Append => append_count += 1,
                Update::Suffix => suffix_count += 1,
                Update::Reparse | Update::Unchanged => {}
            }
            assert_rendered_message(&rendered, &fresh, &authored, &width)?;
        }
        assert!(append_count > 0);
        assert!(suffix_count > 0);
        assert!(
            rendered
                .block
                .text
                .rows()
                .any(|row| row.contains("[literal] *"))
        );
        assert!(rendered.block.text.rows().any(|row| row.contains("x + 1")));
        assert!(
            rendered
                .block
                .metadata
                .decoration
                .iter()
                .any(|span| span.capture == "@markup.strong.markdown_inline")
        );
    }
    Ok(())
}
