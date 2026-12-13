use anyhow::{Context, Result};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};
use forge_buffer::width::WidthProfile;
use forge_transcript::message::{MessageTail, TailEdit};
use forge_transcript::transcript::TranscriptRenderer;

#[test]
fn wrapped_ascii_preview_matches_full_render_across_tail_appends() -> Result<()> {
    use crate::buffer::projection::message_block;

    let width = WidthProfile {
        columns: 24,
        ..WidthProfile::default()
    };
    let mut template = TranscriptRenderer::new(&width)?
        .response(BlockId("long-response".into()), "template")?
        .block;
    let mut node = NodeState::new(
        FoldId(template.id.0.clone()),
        NodeKind::Message,
        NodeDisplay::Full,
    );
    node.lifecycle = NodeLifecycle::Live;
    template.metadata.node = Some(node);
    let mut exchange = crate::storage::test::running_exchange("fold-tail");
    let address = crate::turn::test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 2)?;
    let item = forge_provider_api::ItemId::new("response")?;
    for mut text in [
        "wrapped word ".repeat(18),
        format!("Word {}", "a".repeat(130)),
    ] {
        let mut current =
            message_block(&template, &text, false, &width, &Default::default())?.block;
        let start = current.metadata.fold[0].start;
        assert_eq!(start.row, 0);
        assert!(start.column > 0);
        let mut tail =
            MessageTail::record_projection(&text, true, None).context("ASCII message tail")?;
        for (index, delta) in [" continuing", "embedded", " with spaces", " λ", " ending"]
            .into_iter()
            .enumerate()
        {
            let append = crate::exchange::MessageAppend {
                turn: address.clone(),
                item: item.clone(),
                offset: text.len(),
                sequence: index as u64 + 1,
                text: delta.into(),
                may_change_input_ownership: false,
            };
            text.push_str(delta);
            let expected =
                message_block(&current, &text, false, &width, &Default::default())?.block;
            let TailEdit::Replace(next) = tail.append(&current, &append, &width)? else {
                panic!("the source-preserving message tail must append");
            };
            assert_eq!(*next, expected, "{delta:?}");
            assert_eq!(next.metadata.fold[0].start, start);
            current = *next;
        }
    }
    Ok(())
}

#[test]
fn unicode_preview_keeps_its_sealed_boundary_across_fragmented_appends() -> Result<()> {
    use crate::buffer::projection::message_block;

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
    let mut exchange = crate::storage::test::running_exchange("unicode-fold");
    let address = crate::turn::test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 2)?;
    let item = forge_provider_api::ItemId::new("unicode-fold")?;
    for mut text in ["東京の語を含む繰り返し ".repeat(24), "界".repeat(180)] {
        let initial = message_block(&template, &text, false, &width, &Default::default())?;
        let mut block = initial.block;
        let mut tail = initial
            .message_tail
            .context("Unicode message has no tail")?;
        let start = block.metadata.fold[0].start;
        for (index, delta) in ["👩", "\u{200d}", "💻", "❤", "\u{fe0f}", "\t終"]
            .into_iter()
            .enumerate()
        {
            let append = crate::exchange::MessageAppend {
                turn: address.clone(),
                item: item.clone(),
                offset: text.len(),
                sequence: index as u64 + 1,
                text: delta.into(),
                may_change_input_ownership: false,
            };
            text.push_str(delta);
            let TailEdit::Replace(next) = tail.append(&block, &append, &width)? else {
                panic!("source-preserving Unicode tail must append");
            };
            assert_eq!(tail.sealed_fold(), Some(start));
            let fresh = message_block(&block, &text, false, &width, &Default::default())?;
            assert_eq!(*next, fresh.block);
            block = *next;
        }
    }
    Ok(())
}

#[test]
fn streamed_message_tail_matches_full_markdown_projection() -> Result<()> {
    use crate::buffer::projection::{message_block, message_suffix_block};

    let mut exchange = crate::storage::test::running_exchange("tail");
    let address = crate::turn::test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 2)?;
    let item = forge_provider_api::ItemId::new("prose")?;
    let excerpts = Default::default();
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
        let mut projected = message_block(&template, &authored, false, &width, &excerpts)?;
        let mut append_count = 0;
        let mut suffix_count = 0;

        for (index, fragment) in fragments.into_iter().enumerate() {
            let append = crate::exchange::MessageAppend {
                turn: address.clone(),
                item: item.clone(),
                offset: authored.len(),
                sequence: index as u64 + 1,
                text: fragment.into(),
                may_change_input_ownership: false,
            };
            authored.push_str(fragment);
            let fresh = message_block(&template, &authored, false, &width, &excerpts)?;
            let fast = if let Some(tail) = &mut projected.message_tail {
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
                    .message_tail
                    .as_ref()
                    .map(|tail| tail.resolve_source(&projected.block, &authored, &append, &width))
                    .transpose()?
                    .flatten();
                if let Some((suffix, tail)) = suffix
                    && let Some(mut replacement) =
                        message_suffix_block(&projected.block, suffix, &width)?
                {
                    suffix_count += 1;
                    replacement.message_tail = Some(tail);
                    for (id, action) in projected.action {
                        replacement.action.entry(id).or_insert(action);
                    }
                    projected = replacement;
                } else {
                    projected =
                        message_block(&projected.block, &authored, false, &width, &excerpts)?;
                }
            }
            assert_eq!(
                projected.block, fresh.block,
                "columns={columns}, source={authored:?}"
            );
            for target in &fresh.block.metadata.target {
                assert!(
                    projected.action.contains_key(&target.id),
                    "missing target {}",
                    target.id.0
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
