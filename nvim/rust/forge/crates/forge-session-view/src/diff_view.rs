use anyhow::{Context, Result, ensure};
use forge_buffer::identity::TargetId;
use forge_buffer::{
    block::{BlockAnchor, BufferBlock, ContentLayout, TextPosition},
    identity::{BlockId, FoldId},
    node::{NodeDisplay, NodeKind, NodeState},
};
use forge_diff_view::saved_projection::SavedDiffTarget;
use std::collections::{BTreeMap, HashMap, HashSet};
/// Content column of a block that carries no layout: the reserved marker column alone.
const UNNESTED_INDENT: usize = 2;

pub fn native_nodes(
    block: &mut Vec<BufferBlock>,
    root: &TargetId,
    target: &BTreeMap<TargetId, SavedDiffTarget>,
) {
    // Native sections own continuation markers and compare the final materialized source row.
    block.retain(|block| !block.id.0.ends_with(":more"));
    let position = block
        .iter()
        .enumerate()
        .map(|(index, block)| (block.id.clone(), index))
        .collect::<HashMap<_, _>>();
    let mut parent = Vec::<(usize, FoldId)>::new();
    for (index, block) in block.iter_mut().enumerate() {
        while parent.last().is_some_and(|(end, _)| *end <= index) {
            parent.pop();
        }
        let section = block.metadata.section.first().cloned();
        let descriptor = section
            .as_ref()
            .map(|section| (section.id.clone(), section.open, section.more))
            .or_else(|| {
                block
                    .metadata
                    .fold
                    .first()
                    .map(|fold| (fold.id.clone(), !fold.closed, false))
            });
        if let Some((id, expanded, more)) = descriptor {
            let kind = match target.get(&TargetId(id.0.clone())) {
                Some(target) if target.declaration.is_some() => NodeKind::Group,
                Some(_) => NodeKind::File,
                None => NodeKind::Hunk,
            };
            let mut node = NodeState::new(
                id.clone(),
                kind,
                if expanded {
                    NodeDisplay::Full
                } else {
                    NodeDisplay::Heading
                },
            );
            node.parent = Some(
                parent
                    .last()
                    .map_or_else(|| FoldId(root.0.clone()), |(_, id)| id.clone()),
            );
            node.more = more;
            block.metadata.node = Some(node);
            if let Some(end) = block
                .metadata
                .fold
                .first()
                .and_then(|fold| position.get(&fold.end.block))
            {
                parent.push((*end, id));
            }
        }
        block.metadata.section.clear();
    }
}

pub fn retained_branch(
    transcript: &crate::document::TranscriptDocument,
    id: &TargetId,
    nesting: usize,
) -> Result<Option<Vec<BufferBlock>>> {
    let heading = BlockId(id.0.clone());
    let Some(block) = transcript
        .document
        .block(&heading)
        .filter(|block| diff_indent(block) == nesting)
    else {
        return Ok(None);
    };
    let boundary = BlockId(format!("{}:shared:boundary", id.0));
    if !block
        .metadata
        .fold
        .iter()
        .any(|fold| fold.id.0 == id.0 && fold.end.block == boundary)
    {
        return Ok(None);
    }
    let start = transcript
        .document
        .block_index(&heading)
        .context("retained diff heading disappeared")?;
    let end = transcript
        .document
        .block_index(&boundary)
        .context("retained diff boundary disappeared")?;
    ensure!(end > start, "retained diff boundary precedes its heading");
    Ok(Some(
        transcript
            .document
            .blocks(transcript.document.revision(), start + 1..end + 1)?
            .cloned()
            .collect(),
    ))
}

pub fn diff_indent(heading: &BufferBlock) -> usize {
    heading
        .metadata
        .layout
        .as_ref()
        .map_or(UNNESTED_INDENT, |layout| layout.indent)
}

pub fn nest_branch(
    id: &TargetId,
    mut block: Vec<BufferBlock>,
    nesting: usize,
) -> Result<Vec<BufferBlock>> {
    // Inline diff rows inherit the transcript heading's node depth.
    for block in &mut block {
        block
            .metadata
            .layout
            .get_or_insert(ContentLayout {
                indent: UNNESTED_INDENT,
                marker: None,
                source_indent: 0,
            })
            .indent += nesting;
        forge_transcript::layout::materialize_diff(block)?;
    }
    block.push(BufferBlock {
        id: BlockId(format!("{}:shared:boundary", id.0)),
        text: Default::default(),
        metadata: Default::default(),
    });
    Ok(block)
}

pub fn replace_tree(
    block: &mut Vec<BufferBlock>,
    id: &TargetId,
    replacement: Vec<BufferBlock>,
) -> Result<()> {
    let Some(start) = block.iter().position(|block| block.id.0 == id.0) else {
        return Ok(());
    };
    let Some(fold) = block[start]
        .metadata
        .fold
        .iter()
        .find(|fold| fold.id.0 == id.0)
    else {
        return Ok(());
    };
    let end = block
        .iter()
        .position(|block| block.id == fold.end.block)
        .context("timeline diff boundary disappeared")?;
    ensure!(end >= start, "timeline diff boundary precedes its heading");
    let removed = block[start + 1..=end]
        .iter()
        .map(|block| block.id.clone())
        .collect::<HashSet<_>>();
    let anchor = BlockAnchor {
        block: replacement
            .last()
            .context("timeline diff replacement has no boundary")?
            .id
            .clone(),
        position: TextPosition { row: 0, column: 0 },
    };
    let replacement_end = start + replacement.len();
    block.splice(start + 1..=end, replacement);
    for (index, block) in block.iter_mut().enumerate() {
        if index > start && index <= replacement_end {
            continue;
        }
        for fold in &mut block.metadata.fold {
            if (index == start && fold.id.0 == id.0) || removed.contains(&fold.end.block) {
                fold.end = anchor.clone();
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::block::{
        BlockMetadata, Decoration, FoldRange, Gutter, GutterPlacement, TextChunk, TextRange,
    };
    use forge_buffer::identity::DocumentId;
    use forge_buffer::text::BufferText;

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

    /// Saved diff rows carry no transcript nesting, so the splice places them one level under
    /// the heading they replace the body of, wherever that heading sits.
    #[test]
    fn replacement_rows_nest_under_their_heading() -> Result<()> {
        let mut heading = laid_out_block("changes", "▸ Changed 1 file +1 -0", Some(4))?;
        heading.metadata.fold.push(FoldRange {
            collapsed_suffix: None,
            heading_start: None,
            id: FoldId("changes".into()),
            start: TextPosition { row: 0, column: 0 },
            end: BlockAnchor {
                block: BlockId("changes:body".into()),
                position: TextPosition { row: 1, column: 0 },
            },
            closed: false,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
        });
        let mut block = vec![
            heading,
            laid_out_block("changes:body", "Created notes/wave.txt +1 -0", Some(6))?,
            laid_out_block("following", "● Next row", Some(2))?,
        ];
        let mut source = laid_out_block("changes:shared:file:0:source", "wave", Some(4))?;
        source.metadata.gutter.push(Gutter {
            placement: GutterPlacement::Inline,
            position: TextPosition { row: 0, column: 0 },
            chunk: vec![TextChunk {
                text: "  1 + ".into(),
                capture: "ForgeAddLineNr".into(),
            }],
            priority: 100,
        });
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
                ("changes:shared:file:0", Some(6)),
                ("changes:shared:file:0:source", Some(8)),
                ("changes:shared:boundary", None),
                ("following", Some(2)),
            ]
        );
        assert_eq!(
            block[1].text.row(0),
            Some("    Created notes/wave.txt +1 -0")
        );
        let source = &block[2];
        assert_eq!(source.text.row(0), Some("            wave"));
        assert_eq!(source.metadata.gutter[0].position.column, 6);
        assert_eq!(
            source.metadata.gutter[0].placement,
            GutterPlacement::Overlay
        );
        let emphasis = &source.metadata.visible_decoration[0].range;
        assert_eq!((emphasis.start.column, emphasis.end.column), (12, 16));
        Ok(())
    }

    #[test]
    fn grouped_diff_replacements_keep_siblings_and_rebase_the_enclosing_fold() -> Result<()> {
        use crate::document::{DiffSubtreeEdit, TranscriptDocument, TranscriptEntry};

        fn folded(id: &str, end: &str) -> Result<BufferBlock> {
            let mut block = laid_out_block(id, id, Some(2))?;
            block.metadata.fold.push(FoldRange {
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
            });
            Ok(block)
        }

        let mut sibling = laid_out_block("sibling", "untouched", Some(4))?;
        sibling.metadata.transcript_exchange = Some("sibling metadata stays allocated".into());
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
        let mut loaded =
            crate::sections::SectionProjection::new(&mut source, DocumentId("diff-loaded".into()))?;
        let sibling_id = BlockId("sibling".into());
        let sibling_at = |document: &TranscriptDocument| {
            document
                .document
                .block(&sibling_id)
                .unwrap()
                .metadata
                .transcript_exchange
                .as_ref()
                .unwrap()
                .as_ptr()
        };
        let source_sibling = sibling_at(&source);
        let loaded_sibling = sibling_at(&loaded.document);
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

        assert_eq!(sibling_at(&source), source_sibling);
        assert_eq!(sibling_at(&loaded.document), loaded_sibling);
        for document in [&source, &loaded.document] {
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
}
