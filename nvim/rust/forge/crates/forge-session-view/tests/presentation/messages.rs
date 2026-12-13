use anyhow::{Context, Result};
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};
use forge_buffer::width::WidthProfile;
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

#[test]
fn wrapped_preview_matches_full_projection_across_fragmented_appends() -> Result<()> {
    let width = WidthProfile {
        columns: 24,
        ..WidthProfile::default()
    };
    let mut template = TranscriptRenderer::new(&width)?
        .response(BlockId("unicode-fold".into()), "template")?
        .block;
    let mut node = NodeState::new(
        FoldId(template.id.0.clone()),
        NodeKind::Message,
        NodeDisplay::Full,
    );
    node.lifecycle = NodeLifecycle::Live;
    template.metadata.node = Some(node);
    let mut exchange = forge_exchange::test_support::running_exchange("unicode-fold");
    let address = forge_exchange::turn::test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 2)?;
    let item = forge_provider_api::ItemId::new("unicode-fold")?;
    let ascii = &[" continuing", "embedded", " with spaces", " λ", " ending"][..];
    let unicode = &["👩", "\u{200d}", "💻", "❤", "\u{fe0f}", "\t終"][..];
    for (mut text, fragments) in [
        ("wrapped word ".repeat(18), ascii),
        (format!("Word {}", "a".repeat(130)), ascii),
        ("東京の語を含む繰り返し ".repeat(24), unicode),
        ("界".repeat(180), unicode),
    ] {
        let initial = project(&template, &text, &width)?;
        let mut block = initial.block;
        let mut tail = initial.tail.context("wrapped message has no tail")?;
        let start = block.metadata.fold[0].start;
        assert_eq!(start.row, 0);
        assert!(start.column > 0);
        for (index, &delta) in fragments.iter().enumerate() {
            let append = forge_exchange::MessageAppend {
                turn: address.clone(),
                item: item.clone(),
                offset: text.len(),
                sequence: index as u64 + 1,
                text: delta.into(),
                may_change_input_ownership: false,
            };
            text.push_str(delta);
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

#[test]
fn streamed_message_tail_matches_full_markdown_projection() -> Result<()> {
    let mut exchange = forge_exchange::test_support::running_exchange("tail");
    let address = forge_exchange::turn::test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 2)?;
    let item = forge_provider_api::ItemId::new("prose")?;
    for columns in [28, 80] {
        let width = WidthProfile {
            columns,
            ..WidthProfile::default()
        };
        let renderer = TranscriptRenderer::new(&width)?;
        let mut template = renderer
            .response(BlockId("response-tail".into()), "template")?
            .block;
        let mut node = NodeState::new(
            FoldId(template.id.0.clone()),
            NodeKind::Message,
            NodeDisplay::Full,
        );
        node.lifecycle = NodeLifecycle::Live;
        template.metadata.node = Some(node);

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
        let mut authored = String::new();
        let mut projected = project(&template, &authored, &width)?;
        let mut append_count = 0;
        let mut suffix_count = 0;

        for (index, fragment) in fragments.into_iter().enumerate() {
            let append = forge_exchange::MessageAppend {
                turn: address.clone(),
                item: item.clone(),
                offset: authored.len(),
                sequence: index as u64 + 1,
                text: fragment.into(),
                may_change_input_ownership: false,
            };
            authored.push_str(fragment);
            let fresh = project(&template, &authored, &width)?;
            let fast = if let Some(tail) = &mut projected.tail {
                match tail.append(&projected.block, &append, &width)? {
                    TailEdit::Replace(block) => {
                        projected.block = *block;
                        append_count += 1;
                        true
                    }
                    TailEdit::Unchanged => true,
                    TailEdit::Reparse => false,
                }
            } else {
                false
            };
            if !fast {
                let suffix = projected
                    .tail
                    .as_ref()
                    .map(|tail| tail.resolve_source(&projected.block, &authored, &append, &width))
                    .transpose()?
                    .flatten();
                if let Some((suffix, tail)) = suffix
                    && let Some((block, links)) = replace_suffix(&projected.block, suffix, &width)?
                {
                    suffix_count += 1;
                    projected.block = block;
                    projected.tail = Some(tail);
                    projected
                        .link
                        .retain(|old| !links.iter().any(|new| new.target == old.target));
                    projected.link.extend(links);
                } else {
                    projected = project(&projected.block, &authored, &width)?;
                }
            }
            assert_eq!(
                projected.block, fresh.block,
                "columns={columns}, source={authored:?}"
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
