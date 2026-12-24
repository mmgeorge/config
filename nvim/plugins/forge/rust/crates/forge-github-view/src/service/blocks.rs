use forge_buffer::block::{BlockAnchor, BufferBlock, FoldRange, TextPosition};
use forge_buffer::identity::FoldId;

/// Fold a heading with all following rows of its item or section.
pub(super) fn fold_blocks(blocks: &mut [BufferBlock], identity: String, closed: bool) {
    let (heading, body) = blocks.split_first_mut().expect("fold heading");
    add_fold(heading, identity, body.last().expect("fold body"), closed);
}

/// Fold from the heading to the exclusive end of a later block.
pub(super) fn add_fold(
    heading: &mut BufferBlock,
    identity: String,
    end: &BufferBlock,
    closed: bool,
) {
    heading.metadata.fold.push(FoldRange {
        collapsed_suffix: None,
        heading_start: None,
        collapse_children: false,
        expand_children: false,
        heading_marker: false,
        id: FoldId(identity),
        start: TextPosition { row: 0, column: 0 },
        end: BlockAnchor {
            block: end.id.clone(),
            position: TextPosition {
                row: end.text.row_count(),
                column: 0,
            },
        },
        closed,
    });
}
