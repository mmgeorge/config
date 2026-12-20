mod messages;

use forge_buffer::{
    block::{
        BlockAnchor, BlockMetadata, BufferBlock, ContentLayout, Decoration, FoldRange, Gutter,
        GutterPlacement, TextChunk, TextPosition, TextRange,
    },
    identity::{BlockId, DocumentId, DocumentRevision, FoldId, InputSequence, TargetId, ViewId},
    input::DocumentInput,
    node::{NodeDisplay, NodeKind, NodeState},
    text::BufferText,
    width::WidthProfile,
};
use forge_markdown::suggestion::SuggestionTarget;
use forge_session_view::error::{Context, Result};
use forge_session_view::{
    diff_view::{diff_indent, nest_branch, replace_tree},
    document::{DiffSubtreeEdit, TranscriptChange, TranscriptDocument, TranscriptEntry},
    identity::DisplayRegistry,
    output::OutputDocument,
    presentation::{Activation, OpenPresentation},
    sections::SectionProjection,
    source_excerpt::ExcerptCache,
};
use forge_transcript::{message::MarkdownRole, tool::ToolOutputView};
use std::sync::Arc;

fn block(text: &str) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId("body".into()),
        text: BufferText::from_rows([text])?,
        metadata: Default::default(),
    })
}

fn open() -> Result<OpenPresentation<()>> {
    let id = DocumentId("transcript".into());
    let view = ViewId("first".into());
    let width = WidthProfile::default();
    let entries = vec![TranscriptEntry {
        id: "exchange".into(),
        block: vec![block("first")?],
    }];
    let source = TranscriptDocument::open_projected(
        id.clone(),
        "session".into(),
        0,
        entries,
        view.clone(),
        width.clone(),
    )?;
    OpenPresentation::new(id, view, width, source, DisplayRegistry::default(), false)
}

#[test]
fn a_retained_prefix_cannot_bridge_a_gap_in_visible_revisions() -> Result<()> {
    let mut view = open()?;
    let initial = view.sections.document.document.revision();
    view.apply_activity(vec![block("second")?])?;
    view.apply_activity(vec![block("third")?])?;
    let (patches, snapshot) = view.sync(initial)?;
    assert!(snapshot.is_none());
    assert_eq!(patches.len(), 2);
    assert_eq!(patches[0].next, patches[1].base);
    // Advance the visible document without publishing its patch to the presentation.
    view.sections
        .document
        .document
        .replace_block(block("fourth")?)?;
    let current = view.sections.document.document.revision();
    let (patches, snapshot) = view.sync(initial)?;
    assert!(patches.is_empty());
    assert_eq!(snapshot.context("missing snapshot")?.revision, current);
    assert!(view.sync(DocumentRevision(current.0 + 1)).is_err());
    Ok(())
}

#[test]
fn only_successful_input_advances_the_addressed_view() -> Result<()> {
    let mut view = open()?;
    let mut input = DocumentInput {
        document: view.transcript_id.clone(),
        revision: view.sections.document.document.revision(),
        view: ViewId("first".into()),
        sequence: InputSequence(1),
        action: "navigate".into(),
        block: BlockId("body".into()),
        position: TextPosition { row: 0, column: 0 },
        target: None,
    };
    let activation = |_: &TargetId| Activation::CurrentRevision;
    view.validate_input(&input, activation)?;
    assert!(view.validate_input(&input, activation).is_err());
    input.view = ViewId("second".into());
    view.register(input.view.clone());
    assert!(
        view.status_action::<(), _>(&input.view, input.sequence, || Err(
            forge_session_view::SessionViewError::Rejected("missing target".into())
        ))
        .is_err()
    );
    view.validate_input(&input, activation)?;
    assert!(
        view.status_action(&input.view, input.sequence, || Ok::<
            _,
            forge_session_view::SessionViewError,
        >(()))
        .is_err()
    );
    view.close_view(&input.view)?;
    input.sequence = InputSequence(2);
    assert!(view.validate_input(&input, activation).is_err());
    Ok(())
}

#[test]
fn live_entries_shift_later_edits_and_release_replaced_history() -> Result<()> {
    use forge_session_view::history::{IndexedHistory, LivePosition};
    let view = open()?;
    let mut history = IndexedHistory {
        root: Default::default(),
        entries: ["exchange".into()].into(),
        expanded: [("exchange".into(), Default::default())].into(),
        body: Default::default(),
        text_body: [(BlockId("body".into()), ())].into(),
    };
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
        &view,
        vec![insert("earlier")?, insert("exchange")?, insert("later")?],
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
    assert!(history.entries.is_empty());
    assert!(history.expanded.is_empty());
    assert!(history.text_body.is_empty());
    Ok(())
}

fn projected_entries(
    entries: Vec<TranscriptEntry>,
) -> Result<(TranscriptDocument, SectionProjection)> {
    let mut source =
        TranscriptDocument::initialize(DocumentId("source".into()), "session".into(), 0, entries)?;
    let view = SectionProjection::new(&mut source, DocumentId("view".into()))?;
    Ok((source, view))
}

#[test]
fn updating_a_message_preview_does_not_reproject_its_siblings() -> Result<()> {
    let reply = BlockId("reply".into());
    let sibling = BlockId("sibling".into());
    let width = WidthProfile::default();
    let reply_block = |text: &str| -> Result<_> {
        let mut block = forge_transcript::transcript::TranscriptRenderer::new(&width)?
            .response(reply.clone(), text)?
            .block;
        block.metadata.node = Some(NodeState::new(
            FoldId(reply.0.clone()),
            NodeKind::Message,
            NodeDisplay::Preview,
        ));
        forge_transcript::message::prepare(&mut block, &width)?;
        Ok(block)
    };
    let (mut source, mut view) = projected_entries(vec![TranscriptEntry {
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

    source.append(reply_block("updated\nsecond\nthird\nfourth")?)?;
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
    let (mut source, mut view) = projected_entries(vec![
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
    assert_eq!(view.document.block_owner(&transferred), Some("recipient"));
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
    let (mut source, mut view) = projected_entries(vec![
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
    let mut source = TranscriptDocument::initialize(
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
    let mut loaded = SectionProjection::new(&mut source, DocumentId("diff-loaded".into()))?;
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
            document.block_owner(&BlockId("left:new".into())),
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
    let target = Arc::new(SuggestionTarget::resolve(prompt, None).context("linked source")?);
    let first = cache.render(
        "reply",
        reply,
        MarkdownRole::Response,
        (&width).into(),
        2,
        Some(target),
    )?;
    let preview = first.suggestion.context("first preview")?;
    cache.retain_suggestions([(
        first.block.id.clone(),
        first.target.context("response target")?,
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
fn rejected_demand_preserves_complete_source_and_export_lifetime() -> Result<()> {
    let source = (0..1001)
        .map(|line| format!("line {line}\n"))
        .collect::<String>();
    let output = ToolOutputView::new(forge_transcript::identity::DisplayId::live(0), &source);
    let mut document = OutputDocument::new(DocumentId("tool:test".into()), output.snapshot())?;
    assert!(document.demand(DocumentRevision(1)).is_err());
    let mut revision = DocumentRevision(0);
    loop {
        let delivery = document.demand(revision)?;
        if let Some(patch) = delivery.patch {
            assert!(patch.next_rows - patch.base_rows <= 256);
            revision = patch.next;
        }
        if !delivery.more {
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
fn resident_output_snapshot_keeps_utf8_rows_and_the_captured_end() -> Result<()> {
    let long_row = "a".repeat(65535);
    let saved = format!("first\n{long_row}\u{1b}[31mé\u{1b}[0m\nlast\n");
    let mut output = ToolOutputView::new(forge_transcript::identity::DisplayId::live(0), &saved);
    let mut snapshot = output.complete_snapshot();
    snapshot.expand();
    output.append("later output\n")?;

    let first = snapshot
        .next_batch(256, 65536)?
        .context("first complete row")?;
    assert_eq!(first.row, ["first"]);
    assert!(!first.complete);
    snapshot.accept_batch(&first)?;

    let middle = snapshot
        .next_batch(1, 65536)?
        .context("completed long row")?;
    assert_eq!(middle.row, [long_row + "é"]);
    assert!(!middle.complete);
    snapshot.accept_batch(&middle)?;

    let final_batch = snapshot
        .next_batch(256, 65536)?
        .context("captured last row")?;
    assert_eq!(final_batch.row, ["last"]);
    assert!(final_batch.complete);
    snapshot.accept_batch(&final_batch)?;
    assert!(snapshot.next_batch(256, 65536)?.is_none());
    Ok(())
}
