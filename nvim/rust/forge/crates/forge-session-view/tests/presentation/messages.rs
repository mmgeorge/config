use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};
use forge_buffer::width::WidthProfile;
use forge_session_view::error::{Context, Result};
use forge_session_view::source_excerpt::{ExcerptCache, MessageProjection};
use forge_transcript::message::{MarkdownRole, TailEdit, replace, replace_suffix};
use forge_transcript::transcript::TranscriptRenderer;

/// The full render is independent of the incremental append and suffix paths.
fn project(
    previous: &BufferBlock,
    source: &str,
    width: &WidthProfile,
) -> Result<MessageProjection> {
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
    turn: forge_provider_api::TurnAddress,
    item: forge_provider_api::ItemId,
}

impl LiveMessage {
    fn new(width: &WidthProfile, id: &str) -> Result<Self> {
        let mut template = TranscriptRenderer::new(width)?
            .response(BlockId(id.into()), "template")?
            .block;
        let mut node = NodeState::new(
            FoldId(template.id.0.clone()),
            NodeKind::Message,
            NodeDisplay::Full,
        );
        node.lifecycle = NodeLifecycle::Live;
        template.metadata.node = Some(node);
        let mut exchange = forge_exchange::test_support::running_exchange(id);
        let turn = forge_exchange::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(turn.clone(), 2)?;
        Ok(Self {
            template,
            turn,
            item: forge_provider_api::ItemId::new(id)
                .map_err(forge_exchange::ExchangeError::from)?,
        })
    }

    fn append(
        &self,
        text: &mut String,
        index: usize,
        fragment: &str,
    ) -> forge_exchange::MessageAppend {
        let append = forge_exchange::MessageAppend {
            turn: self.turn.clone(),
            item: self.item.clone(),
            offset: text.len(),
            sequence: index as u64 + 1,
            text: fragment.into(),
            may_change_input_ownership: false,
        };
        text.push_str(fragment);
        append
    }
}

#[test]
fn wrapped_preview_matches_full_projection_across_fragmented_appends() -> Result<()> {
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
        let initial = project(&message.template, &text, &width)?;
        let mut block = initial.block;
        let mut tail = initial.tail.context("wrapped message has no tail")?;
        let start = block.metadata.fold[0].start;
        assert_eq!(start.row, 0);
        assert!(start.column > 0);
        for (index, &delta) in fragments.iter().enumerate() {
            let append = message.append(&mut text, index, delta);
            let TailEdit::Replace(next) = tail.append(&block, &append, &width)? else {
                panic!("source-preserving tail must append");
            };
            assert_eq!(next.metadata.fold[0].start, start);
            let fresh = project(&block, &text, &width)?;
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

fn update_projection(
    projected: &mut MessageProjection,
    append: &forge_exchange::MessageAppend,
    authored: &str,
    width: &WidthProfile,
) -> Result<Update> {
    if let Some(tail) = &mut projected.tail {
        match tail.append(&projected.block, append, width)? {
            TailEdit::Replace(block) => {
                projected.block = *block;
                return Ok(Update::Append);
            }
            TailEdit::Unchanged => return Ok(Update::Unchanged),
            TailEdit::Reparse => {}
        }
        if let Some((suffix, tail)) =
            tail.resolve_source(&projected.block, authored, append, width)?
            && let Some((block, links)) = replace_suffix(&projected.block, suffix, width)?
        {
            projected.block = block;
            projected.tail = Some(tail);
            projected
                .link
                .retain(|old| !links.iter().any(|new| new.target == old.target));
            projected.link.extend(links);
            return Ok(Update::Suffix);
        }
    }
    *projected = project(&projected.block, authored, width)?;
    Ok(Update::Reparse)
}

fn assert_projection(
    projected: &MessageProjection,
    fresh: &MessageProjection,
    source: &str,
    width: &WidthProfile,
) -> Result<()> {
    assert_eq!(
        projected.block, fresh.block,
        "columns={}, source={source:?}",
        width.columns
    );
    for target in &fresh.block.metadata.target {
        assert!(
            projected.link.iter().any(|link| link.target == target.id),
            "missing target {}",
            target.id.0
        );
    }
    for link in &fresh.link {
        assert!(
            projected
                .link
                .iter()
                .any(|current| current.target == link.target
                    && current.destination == link.destination),
            "lost destination for {:?}",
            link.target
        );
    }
    projected.block.validate()?;
    Ok(())
}

#[test]
fn streamed_message_tail_matches_full_markdown_projection() -> Result<()> {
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
        let mut projected = project(&message.template, &authored, &width)?;
        let mut append_count = 0;
        let mut suffix_count = 0;

        for (index, fragment) in fragments.into_iter().enumerate() {
            let append = message.append(&mut authored, index, fragment);
            let fresh = project(&message.template, &authored, &width)?;
            match update_projection(&mut projected, &append, &authored, &width)? {
                Update::Append => append_count += 1,
                Update::Suffix => suffix_count += 1,
                Update::Reparse | Update::Unchanged => {}
            }
            assert_projection(&projected, &fresh, &authored, &width)?;
        }
        assert!(append_count > 0);
        assert!(suffix_count > 0);
        assert!(
            projected
                .block
                .text
                .rows()
                .any(|row| row.contains("[literal] *"))
        );
        assert!(projected.block.text.rows().any(|row| row.contains("x + 1")));
        assert!(
            projected
                .block
                .metadata
                .decoration
                .iter()
                .any(|span| span.capture == "@markup.strong.markdown_inline")
        );
    }
    Ok(())
}
