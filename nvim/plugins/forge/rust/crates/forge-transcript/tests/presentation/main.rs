mod messages;
mod tools;

use forge_buffer::{
    block::{
        BlockAnchor, BlockMetadata, BufferBlock, ContentLayout, Decoration, FoldRange, Gutter,
        GutterPlacement, TargetRange, TextChunk, TextPosition, TextRange,
    },
    identity::{BlockId, DocumentId, DocumentRevision, FoldId, InputSequence, TargetId, ViewId},
    input::DocumentInput,
    node::{NodeDisplay, NodeKind, NodeState},
    text::BufferText,
    width::WidthProfile,
};
use forge_transcript::error::{Context, Result};
use forge_transcript::{
    action::TranscriptAction,
    diff_view::{diff_indent, nest_branch, replace_tree},
    entry_document::{DiffSubtreeEdit, TranscriptChange, EntryDocument, TranscriptEntry},
    identity::DisplayRegistry,
    output_document::OutputDocument,
    Transcript,
    sections::VisibleSections,
    source_excerpt::ExcerptCache,
};
use forge_transcript::{message::MarkdownRole, tool_output::ToolOutputView};
use std::sync::Arc;

fn block(text: &str) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId("body".into()),
        text: BufferText::from_rows([text])?,
        metadata: Default::default(),
    })
}

fn open() -> Result<Transcript> {
    open_with(block("first")?)
}

fn open_with(block: BufferBlock) -> Result<Transcript> {
    let id = DocumentId("transcript".into());
    let view = ViewId("first".into());
    let width = WidthProfile::default();
    let entries = vec![TranscriptEntry {
        id: "exchange".into(),
        block: vec![block],
    }];
    let source = EntryDocument::initialize(
        id.clone(),
        "session".into(),
        0,
        entries,
    )?;
    Transcript::new(id, view, width, source, DisplayRegistry::default())
}

fn open_saved(
    session: &str,
    entry: forge_transcript::render::RenderedEntry,
    width: &WidthProfile,
) -> Result<Transcript> {
    use forge_transcript::history::entry::DocumentPage;

    let page = DocumentPage {
        entries: vec![entry],
        history_root: Default::default(),
        before: None,
    };
    let (view, _) = Transcript::open(
        DocumentId(session.into()), ViewId("transcript".into()), width.clone(),
        &saved_timeline(session, &Default::default()), Some(page),
        Vec::new(), std::time::Instant::now(),
    )?;
    Ok(view)
}

fn saved_timeline<'a>(
    session_id: &'a str,
    positions: &'a std::collections::HashMap<String, usize>,
) -> forge_transcript::update::TimelineView<'a> {
    forge_transcript::update::TimelineView {
        session_id, revision: 0, entries: &[], positions, comparison: None,
        heading_display: Default::default(), now_ms: 33,
    }
}

#[test]
fn a_retained_prefix_cannot_bridge_a_gap_in_visible_revisions() -> Result<()> {
    let mut view = open()?;
    let initial = view.sections.document.document.revision();
    view.apply_activity(vec![block("second")?])?;
    view.apply_activity(vec![block("third")?])?;
    let (patches, snapshot, _) = view.sync(initial)?;
    assert!(snapshot.is_none());
    assert_eq!(patches.len(), 2);
    assert_eq!(patches[0].next, patches[1].base);
    // Advance the visible document without publishing its patch to the presentation.
    view.sections
        .document
        .document
        .replace_block(block("fourth")?)?;
    let current = view.sections.document.document.revision();
    let (patches, snapshot, _) = view.sync(initial)?;
    assert!(patches.is_empty());
    assert_eq!(snapshot.context("missing snapshot")?.revision, current);
    assert!(view.sync(DocumentRevision(current.0 + 1)).is_err());
    Ok(())
}

#[test]
fn only_successful_input_advances_the_addressed_view() -> Result<()> {
    let mut view = open()?;
    let mut input = DocumentInput {
        document: view.id().clone(),
        revision: view.sections.document.document.revision(),
        view: ViewId("first".into()),
        sequence: InputSequence(1),
        action: "navigate".into(),
        block: BlockId("body".into()),
        position: TextPosition { row: 0, column: 0 },
        target: None,
    };
    view.validate_input(&input)?;
    assert!(!view.open_view(input.view.clone(), WidthProfile::default())?);
    assert!(view.validate_input(&input).is_err());
    input.view = ViewId("second".into());
    view.open_view(input.view.clone(), WidthProfile::default())?;
    input.block = BlockId("missing".into());
    assert!(view.validate_input(&input).is_err());
    input.block = BlockId("body".into());
    view.validate_input(&input)?;
    assert!(view.validate_input(&input).is_err());
    view.close_view(&input.view)?;
    input.sequence = InputSequence(2);
    assert!(view.validate_input(&input).is_err());
    Ok(())
}

#[test]
fn stale_source_link_checks_the_current_utf8_column() -> Result<()> {
    let target = TargetId("source:recipe".into());
    let mut linked = block("  > cacao")?;
    linked.metadata.layout = Some(ContentLayout {
        indent: 4,
        marker: None,
        source_indent: 2,
    });
    linked.metadata.target.push(TargetRange {
        id: target.clone(),
        range: TextRange {
            start: TextPosition { row: 0, column: 4 },
            end: TextPosition { row: 0, column: 9 },
        },
    });
    let url = "file:///workspace/recipes.txt#L2";
    let mut view = open_with(linked.clone())?;
    view.action.insert(
        target.clone(),
        TranscriptAction::SourceLine { url: url.into(), prefix: 2 },
    );
    let revision = view.sections.document.document.revision();
    linked.text = BufferText::from_rows(["  > café"])?;
    view.apply_activity(vec![linked])?;
    assert_ne!(view.sections.document.document.revision(), revision);

    let mut input = DocumentInput {
        document: view.id().clone(),
        revision,
        view: ViewId("first".into()),
        sequence: InputSequence(1),
        action: "activate".into(),
        block: BlockId("body".into()),
        position: TextPosition { row: 0, column: 8 },
        target: Some(target),
    };
    assert!(view.activate(&input).is_err());
    input.position.column = 7;
    assert!(matches!(
        view.activate(&input)?,
        TranscriptAction::Url { url: selected, column: Some(3) } if selected == url
    ));
    Ok(())
}

#[test]
fn live_entries_shift_later_edits_and_release_replaced_history() -> Result<()> {
    use forge_transcript::history::LivePosition;
    use forge_transcript::render::{EntrySource, render};
    use forge_transcript::saved::{DocumentTextBody, DocumentTextRole};

    let width = WidthProfile::default();
    let exchange = forge_exchange::test_support::running_exchange("exchange");
    let mut entry = render(
        EntrySource::standalone(&exchange), &width, 33, false,
        &Default::default(), &Default::default(), &mut DisplayRegistry::default(),
    )?;
    let prompt = BlockId(format!("{}:prompt", exchange.id));
    let text = exchange.prompt.as_bytes();
    entry.fork_source = Some("session".into());
    entry.text_body.insert(
        prompt.clone(),
        DocumentTextBody::new(
            "opening", text.len(), Arc::from(text), DocumentTextRole::Prompt,
        ),
    );
    let mut view = open_saved("session", entry, &width)?;
    let mut history = view.history.take().context("missing saved history")?;
    assert!(history.contains("exchange"));
    assert_eq!(view.transcript.entry_for_block(&prompt), Some("exchange"));
    assert_eq!(history.text_body[&prompt].text()?, exchange.prompt);
    history.expanded.insert("exchange".into(), Default::default());
    let insert = |id: &str| -> Result<_> {
        let mut item = block(id)?;
        item.id = BlockId(id.into());
        Ok(TranscriptChange::Insert {
            index: 0,
            entry: TranscriptEntry {
                id: id.into(),
                block: vec![item],
            },
        })
    };
    let changes = history.merge(
        &view.transcript,
        vec![insert("earlier")?, insert("exchange")?, insert("later")?],
        |_| None,
        |id| {
            Some(LivePosition {
                rank: ["earlier", "exchange", "later"]
                    .iter()
                    .position(|entry| *entry == id)?,
                order: None,
                exchange: id == "exchange",
            })
        },
    )?;
    assert!(matches!(
        changes.as_slice(),
        [
            TranscriptChange::Insert { index: 0, .. },
            TranscriptChange::Replace { index: 1, .. },
            TranscriptChange::Insert { index: 2, .. },
        ]
    ));
    assert!(!history.contains("exchange"));
    assert!(history.expanded.is_empty());
    assert!(history.text_body.is_empty());
    Ok(())
}

fn source_and_view(
    entries: Vec<TranscriptEntry>,
) -> Result<(EntryDocument, VisibleSections)> {
    let mut source =
        EntryDocument::initialize(DocumentId("source".into()), "session".into(), 0, entries)?;
    let view = VisibleSections::new(&mut source, DocumentId("view".into()))?;
    Ok((source, view))
}

#[test]
fn updating_a_message_preview_does_not_replace_its_siblings() -> Result<()> {
    let reply = BlockId("reply".into());
    let sibling = BlockId("sibling".into());
    let width = WidthProfile::default();
    let reply_block = |text: &str| -> Result<_> {
        let mut block =
            forge_transcript::blocks::response(&width, reply.clone(), text, None)?.block;
        block.metadata.node = Some(NodeState::new(
            FoldId(reply.0.clone()),
            NodeKind::Message,
            NodeDisplay::Preview,
        ));
        forge_transcript::message::prepare(&mut block, &width)?;
        Ok(block)
    };
    let (mut source, mut view) = source_and_view(vec![TranscriptEntry {
        id: "entry".into(),
        block: vec![
            BufferBlock {
                id: sibling.clone(),
                text: BufferText::from_rows(["Source sibling"])?,
                metadata: Default::default(),
            },
            reply_block("first\nsecond\nthird\nfourth")?,
        ],
    }])?;
    assert_eq!(
        view.document
            .document
            .block(&reply)
            .unwrap()
            .text
            .row_count(),
        3
    );
    let mut retained = view
        .document
        .document
        .block(&sibling)
        .context("sibling")?
        .clone();
    retained.text = BufferText::from_rows(["Retained view sibling"])?;
    view.document.document.replace_block(retained)?;

    source.replace_block(reply_block("updated\nsecond\nthird\nfourth")?)?;
    view.refresh(&mut source)?;

    assert_eq!(
        view.document.document.block(&sibling).unwrap().text.row(0),
        Some("Retained view sibling")
    );
    assert_eq!(
        view.document.document.block(&reply).unwrap().text.row(0),
        Some("updated")
    );
    assert_eq!(
        view.document
            .document
            .block(&reply)
            .unwrap()
            .text
            .row_count(),
        3
    );
    Ok(())
}

#[test]
fn structural_edits_address_the_inserted_removed_and_transferred_entries() -> Result<()> {
    let (mut source, mut view) = source_and_view(vec![
        text_entry("stable", &["stable-block"])?,
        text_entry("former", &["former-block", "transferred-block"])?,
        text_entry("deleted", &["deleted-block"])?,
    ])?;
    let stable_id = BlockId("stable-block".into());
    let mut stable = view
        .document
        .document
        .block(&stable_id)
        .context("stable block is missing")?
        .clone();
    stable.text = BufferText::from_rows(["retained layout"])?;
    view.document.document.replace_block(stable)?;

    source.apply_event(
        "session",
        0,
        1,
        vec![
            TranscriptChange::Replace {
                index: 1,
                entry: text_entry("former", &["former-block"])?,
            },
            TranscriptChange::Remove {
                index: 2,
                id: "deleted".into(),
            },
            TranscriptChange::Insert {
                index: 1,
                entry: text_entry("recipient", &["transferred-block"])?,
            },
            TranscriptChange::Insert {
                index: 3,
                entry: text_entry("tail", &["tail-block"])?,
            },
        ],
    )?;
    view.refresh(&mut source)?;

    assert!(
        view.document
            .entry_ids()
            .eq(["stable", "recipient", "former", "tail"])
    );
    let transferred = BlockId("transferred-block".into());
    assert_eq!(view.document.entry_for_block(&transferred), Some("recipient"));
    assert_eq!(
        view.document
            .document
            .block(&transferred)
            .unwrap()
            .text
            .row(0),
        Some("transferred-block")
    );
    assert!(
        view.document
            .document
            .block(&BlockId("deleted-block".into()))
            .is_none()
    );
    let stable = view
        .document
        .document
        .block(&stable_id)
        .context("stable block is missing")?;
    assert_eq!(stable.text.row(0), Some("retained layout"));
    assert!(view.refresh(&mut source)?.is_empty());
    Ok(())
}

#[test]
fn replacing_a_scope_reorders_indexed_loaded_entries() -> Result<()> {
    let (mut source, mut view) = source_and_view(vec![
        text_entry("first", &["first-block"])?,
        text_entry("removed", &["removed-block"])?,
        text_entry("second", &["second-block"])?,
    ])?;

    source.replace_scope(
        vec![
            text_entry("second", &["second-block"])?,
            text_entry("inserted", &["inserted-block"])?,
            text_entry("first", &["first-block"])?,
        ],
        1,
    )?;
    view.refresh(&mut source)?;

    assert!(
        view.document
            .entry_ids()
            .eq(["second", "inserted", "first"])
    );
    assert_eq!(view.document.entry_position("first"), Some(2));
    assert!(
        view.document
            .document
            .block(&BlockId("removed-block".into()))
            .is_none()
    );
    assert!(view.refresh(&mut source)?.is_empty());
    Ok(())
}

fn text_entry(id: &str, blocks: &[&str]) -> Result<TranscriptEntry> {
    Ok(TranscriptEntry {
        id: id.to_owned(),
        block: blocks
            .iter()
            .map(|&block| {
                Ok(BufferBlock {
                    id: BlockId(block.to_owned()),
                    text: BufferText::from_rows([block])?,
                    metadata: Default::default(),
                })
            })
            .collect::<Result<_>>()?,
    })
}

/// Build one block whose content column is `indent`, or unset when absent.
fn laid_out_block(id: &str, row: &str, indent: Option<usize>) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId(id.into()),
        text: BufferText::from_rows([row])?,
        metadata: BlockMetadata {
            layout: indent.map(|indent| ContentLayout {
                indent,
                marker: None,
                source_indent: 0,
            }),
            ..Default::default()
        },
    })
}

fn heading_fold(id: &str, end: &str) -> FoldRange {
    FoldRange {
        collapsed_suffix: None,
        heading_start: None,
        id: FoldId(id.into()),
        start: TextPosition { row: 0, column: 0 },
        end: BlockAnchor {
            block: BlockId(end.into()),
            position: TextPosition { row: 1, column: 0 },
        },
        closed: false,
        collapse_children: false,
        expand_children: false,
        heading_marker: false,
    }
}

fn added_line(id: &str, text: &str, indent: Option<usize>) -> Result<BufferBlock> {
    let mut source = laid_out_block(id, text, indent)?;
    source.metadata.gutter.push(Gutter {
        placement: GutterPlacement::Inline,
        position: TextPosition { row: 0, column: 0 },
        chunk: vec![TextChunk {
            text: "  1 + ".into(),
            capture: "ForgeAddLineNr".into(),
        }],
        priority: 100,
    });
    Ok(source)
}

#[test]
fn top_level_edits_start_at_the_guide_edge() -> Result<()> {
    let heading = laid_out_block("edits", "Edits 1 file +1 -0", Some(2))?;
    let rows = vec![
        laid_out_block("file", "Modified wave.txt +1 -0", None)?,
        laid_out_block("hunk", "@@ -1,1 +1,2 @@", None)?,
        added_line("source", "    wave", None)?,
    ];
    let rows = nest_branch(&TargetId("edits".into()), rows, diff_indent(&heading))?;
    assert_eq!(rows[0].text.row(0), Some("Modified wave.txt +1 -0"));
    assert_eq!(rows[1].text.row(0), Some("@@ -1,1 +1,2 @@"));
    assert_eq!(rows[2].metadata.gutter[0].position.column, 0);
    assert_eq!(rows[2].text.row(0), Some("          wave"));
    Ok(())
}

#[test]
fn replacement_rows_preserve_relative_indent_and_source_ranges() -> Result<()> {
    let mut heading = laid_out_block("changes", "▸ Changed 1 file +1 -0", Some(4))?;
    heading
        .metadata
        .fold
        .push(heading_fold("changes", "changes:body"));
    let mut block = vec![
        heading,
        laid_out_block("changes:body", "Created notes/wave.txt +1 -0", Some(6))?,
        laid_out_block("following", "● Next row", Some(2))?,
    ];
    let mut source = added_line("changes:shared:file:0:source", "wave", Some(4))?;
    source.metadata.visible_decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition { row: 0, column: 4 },
        },
        capture: "ForgeInlineAddBg".into(),
        priority: 200,
    });
    let replacement = vec![
        laid_out_block(
            "changes:shared:file:0",
            "Created notes/wave.txt +1 -0",
            None,
        )?,
        source,
    ];
    let id = TargetId("changes".into());
    let replacement = nest_branch(&id, replacement, diff_indent(&block[0]))?;
    replace_tree(&mut block, &id, replacement)?;
    let indent = block
        .iter()
        .map(|block| {
            (
                block.id.0.as_str(),
                block.metadata.layout.as_ref().map(|layout| layout.indent),
            )
        })
        .collect::<Vec<_>>();
    assert_eq!(
        indent,
        [
            ("changes", Some(4)),
            ("changes:shared:file:0", Some(4)),
            ("changes:shared:file:0:source", Some(6)),
            ("changes:shared:boundary", None),
            ("following", Some(2)),
        ]
    );
    assert_eq!(block[1].text.row(0), Some("  Created notes/wave.txt +1 -0"));
    let source = &block[2];
    assert_eq!(source.text.row(0), Some("          wave"));
    assert_eq!(source.metadata.gutter[0].position.column, 4);
    assert_eq!(
        source.metadata.gutter[0].placement,
        GutterPlacement::Overlay
    );
    let emphasis = &source.metadata.visible_decoration[0].range;
    assert_eq!((emphasis.start.column, emphasis.end.column), (10, 14));
    Ok(())
}

#[test]
fn grouped_diff_replacements_keep_siblings_and_rebase_the_enclosing_fold() -> Result<()> {
    fn folded(id: &str, end: &str) -> Result<BufferBlock> {
        let mut block = laid_out_block(id, id, Some(2))?;
        block.metadata.fold.push(heading_fold(id, end));
        Ok(block)
    }

    let sibling = laid_out_block("sibling", "untouched", Some(4))?;
    let mut source = EntryDocument::initialize(
        DocumentId("diff-source".into()),
        "session".into(),
        1,
        vec![TranscriptEntry {
            id: "owner".into(),
            block: vec![
                folded("outer", "right:old")?,
                folded("left", "left:old")?,
                laid_out_block("left:old", "old left", Some(4))?,
                sibling,
                folded("right", "right:old")?,
                laid_out_block("right:old", "old right", Some(4))?,
            ],
        }],
    )?;
    let mut loaded = VisibleSections::new(&mut source, DocumentId("diff-loaded".into()))?;
    let sibling_id = BlockId("sibling".into());
    let revision = source.document.revision();
    let edit = |heading: &str| -> Result<DiffSubtreeEdit> {
        Ok(DiffSubtreeEdit {
            heading: BlockId(heading.to_owned()),
            previous_end: BlockId(format!("{heading}:old")),
            block: nest_branch(
                &TargetId(heading.to_owned()),
                vec![laid_out_block(
                    &format!("{heading}:new"),
                    "new row",
                    Some(2),
                )?],
                2,
            )?,
        })
    };

    let changed = source.replace_diff_subtrees(vec![edit("right")?, edit("left")?])?;
    assert_eq!(source.document.revision().0, revision.0 + 1);
    assert_eq!(changed.len(), 2);
    loaded.replace_diff_branches(&mut source, changed)?;
    loaded.refresh(&mut source)?;

    for document in [&source, &loaded.document] {
        assert_eq!(
            document.document.block(&sibling_id).unwrap().text.row(0),
            Some("untouched")
        );
        let outer = document.document.block(&BlockId("outer".into())).unwrap();
        assert_eq!(outer.metadata.fold[0].end.block.0, "right:shared:boundary");
        assert_eq!(
            document.entry_for_block(&BlockId("left:new".into())),
            Some("owner")
        );
        assert!(
            document
                .document
                .block(&BlockId("right:old".into()))
                .is_none()
        );
    }
    Ok(())
}

#[test]
fn linked_diff_rows_are_literal_and_only_requested_by_responses() -> Result<()> {
    let mut cache = ExcerptCache::default();
    let width = WidthProfile::default();
    let reply = "```diff a.rs@main..feature\n```\n\n```diff b.rs@feature\n```\n\nAfter";
    let render =
        |cache: &ExcerptCache, role| cache.render("reply", reply, role, (&width).into(), 2, None);
    assert!(render(&cache, MarkdownRole::Commentary)?.syntax.is_none());
    let first = render(&cache, MarkdownRole::Response)?;
    let job = first.syntax.context("missing comparison requests")?;
    let resolved = cache.linked_diff.entry(first.block.id).or_default();
    resolved.insert(
        job.linked_diff[0].clone(),
        Ok("@@ -1 +1 @@\n-old\n+[link](file:///example)".into()),
    );
    resolved.insert(job.linked_diff[1].clone(), Err("missing hunk".into()));
    let result = render(&cache, MarkdownRole::Response)?;
    result.block.validate()?;
    assert!(result.link.is_empty());
    assert!(result.block.metadata.target.is_empty());
    assert_eq!(result.block.metadata.gutter.len(), 2);
    let rows = result.block.text.wire_rows();
    assert!(rows.contains(&"+[link](file:///example)"));
    assert!(rows.contains(&"Diff unavailable · missing hunk"));
    assert_eq!(rows.last(), Some(&"After"));
    Ok(())
}

#[test]
fn reflow_reuses_the_settled_suggestion_target() -> Result<()> {
    let mut cache = ExcerptCache::default();
    let width = WidthProfile::default();
    let prompt = "Improve this\n\n```lua a.lua#L1-L3\none\ntwo\nthree\n```";
    let reply = "Clearer.\n\n```suggestion 2-2\nTWO\n```\n";
    let first = cache.render(
        "reply",
        reply,
        MarkdownRole::Response,
        (&width).into(),
        2,
        Some(prompt),
    )?;
    let preview = first.suggestion.context("first preview")?;
    cache.retain_suggestions([(
        first.block.id.clone(),
        first.suggestion_source.context("response source")?,
    )]);
    let next = cache.render(
        "reply",
        reply,
        MarkdownRole::Response,
        (&width).into(),
        2,
        None,
    )?;
    assert_eq!(
        next.suggestion.context("reflowed preview")?.target,
        preview.target
    );
    assert_eq!(next.block.text.wire_rows(), first.block.text.wire_rows());
    Ok(())
}

#[test]
fn warm_fork_shows_the_saved_reply_without_inheriting_suggestion_pages() -> Result<()> {
    use forge_exchange::turn::test_support::{ObserveEvent as _, address, message, message_completed};
    use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
    use forge_transcript::action::TranscriptAction;
    use forge_transcript::render::{EntrySource, render};
    use forge_transcript::saved::{DocumentTextBody, DocumentTextRole};

    let width = WidthProfile::default();
    let prompt = "Expand this\n\n```rust orchid.rs#L1-L1\nseed();\n```";
    let reply = format!(
        "Start the tray.\n\n```suggestion 1-1\n{}```\n\nLabel the tray. [Guide](https://example.test/trays)",
        "water();\n".repeat(260)
    );
    let mut exchange = forge_exchange::test_support::running_exchange("tray");
    exchange.prompt = prompt.into();
    exchange.opening = forge_exchange::ExchangeOpening::user_text(prompt.into());
    let turn = address(&exchange, "sprout");
    exchange.start_turn(turn.clone(), 30)?;
    exchange.observe_event(
        &message(&turn, "reply", Some(forge_provider_api::AgentMessageRole::Response), &reply),
        31,
    )?;
    exchange.observe_event(&message_completed(&turn, "reply", &reply), 32)?;
    exchange.turn_mut(&turn)?.finish(
        TurnOutcome::Completed { stop_reason: TurnEndReason::Normal },
        33,
    )?;
    exchange.finish(forge_exchange::ExchangeOutcome::Complete, 33)?;
    let mut parent = render(
        EntrySource::standalone(&exchange), &width, 33, false,
        &Default::default(), &Default::default(), &mut DisplayRegistry::default(),
    )?;
    use forge_exchange::timeline::order::{DisplayKind, DisplayOrder};
    parent.order = Some(DisplayOrder(33, DisplayKind::Exchange, 1));
    parent.fork_source = Some("greenhouse".into());
    let id = parent.suggestion.keys().next().cloned().context("missing source comparison")?;
    parent.text_body.insert(id.clone(), DocumentTextBody::new(
        "orchid-reply", reply.len(), Arc::from(reply.as_bytes()), DocumentTextRole::Response,
    ));
    let parent = open_saved("greenhouse", parent, &width)?;
    let response = parent.transcript.document.block(&id).context("missing source reply")?;
    assert!(response.metadata.section.iter().any(|section| section.more));
    let mut page = parent.fork_page("tray", false).context("missing fork history")?;
    let inherited = page.entries.pop().context("missing fork entry")?;
    let mut fork = open_saved("annex", inherited, &width)?;
    for columns in [None, Some(96)] {
        if let Some(columns) = columns {
            let profile = WidthProfile { columns, ..width.clone() };
            fork.resize_view(&ViewId("transcript".into()), profile)?;
            fork.redraw(&saved_timeline("annex", &Default::default()), None, Vec::new())?;
        }
        let response = fork.transcript.document.block(&id).context("missing inherited reply")?;
        assert!(response.metadata.section.is_empty());
        assert!(response.metadata.gutter.is_empty());
        assert!(response.text.rows().any(|row| row.contains("water();")));
        assert!(response.text.rows().any(|row| row.contains("Label the tray.")));
        assert!(!fork.action.values().any(|action| matches!(action, TranscriptAction::Suggestion { .. })));
        assert!(fork.action.values().any(|action| matches!(
            action, TranscriptAction::Url { url, .. } if url == "https://example.test/trays"
        )));
        assert!(fork.syntax.values().all(|job| job.suggestion.is_none()));
    }
    Ok(())
}

#[test]
fn rejected_demand_preserves_complete_source_and_export_lifetime() -> Result<()> {
    let source = (0..1001)
        .map(|line| format!("line {line}\n"))
        .collect::<String>();
    let output = ToolOutputView::new(forge_transcript::identity::DisplayId::live(0), &source);
    let mut document = OutputDocument::new(DocumentId("tool:test".into()), output.snapshot())?;
    assert!(document.demand(DocumentRevision(1)).is_err());
    let mut revision = DocumentRevision(0);
    loop {
        let page = document.demand(revision)?;
        if let Some(patch) = page.patch {
            assert!(patch.next_rows - patch.base_rows <= 256);
            revision = patch.next;
        }
        if !page.more {
            break;
        }
    }
    assert_eq!(
        document
            .snapshot()
            .block
            .iter()
            .map(|block| block.text.row_count())
            .sum::<usize>(),
        1001
    );
    let directory = tempfile::tempdir()?;
    let path = document.export()?;
    assert!(!path.starts_with(directory.path()));
    assert_eq!(std::fs::read_to_string(&path)?, source);
    document.close()?;
    assert!(!path.exists());
    Ok(())
}

#[test]
fn captured_output_snapshot_keeps_utf8_rows_and_the_captured_end() -> Result<()> {
    let long_row = "a".repeat(65535);
    let saved = format!("first\n{long_row}\u{1b}[31mé\u{1b}[0m\nlast\n");
    let mut output = ToolOutputView::new(forge_transcript::identity::DisplayId::live(0), &saved);
    let snapshot = output.complete_snapshot();
    output.append("later output\n")?;

    let mut document = OutputDocument::new(DocumentId("tool:test".into()), snapshot)?;
    let mut revision = DocumentRevision(0);
    for (index, (text, more)) in [("first".to_owned(), true), (long_row + "é", true), ("last".to_owned(), false)]
        .into_iter()
        .enumerate()
    {
        let page = document.demand(revision)?;
        assert_eq!(page.more, more);
        revision = page.patch.context("new output page")?.next;
        let published = document.snapshot();
        assert_eq!(published.block.len(), index + 1);
        assert_eq!(published.block[index].text.rows().collect::<Vec<_>>(), [text.as_str()]);
    }
    let end = document.demand(revision)?;
    assert!(end.patch.is_none());
    assert!(!end.more);
    Ok(())
}
