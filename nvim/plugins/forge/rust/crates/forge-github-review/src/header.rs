//! Shared presentation for GitHub issue and pull request field rows.

use forge_buffer::ContractError;
use forge_buffer::block::{
    BlockMetadata, BufferBlock, Decoration, EditableRegion, Gutter, TextChunk, TextPosition,
    TextRange,
};
use forge_buffer::identity::{BlockId, EditSequence, RegionId, RegionRevision};
use forge_buffer::text::BufferText;
use forge_github::header::{parse_assignees, parse_labels};

/// Present generated information with its label outside the searchable value.
pub fn label(block: &mut BufferBlock, name: &str) {
    block.metadata.gutter.push(Gutter {
        placement: Default::default(),
        position: TextPosition { row: 0, column: 0 },
        chunk: vec![TextChunk {
            text: prefix(name),
            capture: "ForgeStatusLabel".into(),
        }],
        priority: 110,
    });
}

/// Give each picker a physical row while limiting staged edits to its value bytes.
/// Leave descriptions, comments and other multiline regions to the Markdown renderer.
pub fn scalar(
    region: &RegionId,
    value: &str,
    revision: RegionRevision,
    sequence: EditSequence,
    editable: bool,
) -> Result<Option<BufferBlock>, ContractError> {
    let (name, capture) = match region.0.as_str() {
        "title" => ("Title", "ForgeStatusPath"),
        "reviewers" => ("Reviewers", "ForgeReviewPending"),
        "status" => ("Status", status_capture(value)),
        "assignees" => ("Assignees", "Normal"),
        "labels" => ("Labels", "Normal"),
        "milestone" => ("Milestone", "ForgeStatusBranch"),
        "base" => ("Base", "ForgeStatusBranch"),
        _ => return Ok(None),
    };
    let label = prefix(name);
    let range = TextRange {
        start: TextPosition {
            row: 0,
            column: label.len(),
        },
        end: TextPosition {
            row: 0,
            column: label.len() + value.len(),
        },
    };
    let mut metadata = BlockMetadata::default();
    metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: range.start,
        },
        capture: "ForgeStatusLabel".into(),
        priority: 110,
    });
    if !value.is_empty() {
        metadata.decoration.push(Decoration {
            range: range.clone(),
            capture: capture.into(),
            priority: 100,
        });
    }
    if editable {
        metadata.editable_region.push(EditableRegion {
            id: region.clone(),
            revision,
            sequence,
            range,
        });
    }
    Ok(Some(BufferBlock {
        id: BlockId(format!("region:{}", region.0)),
        text: BufferText::from_row_parts([[label.as_str(), value]])?,
        metadata,
    }))
}

/// Keep lifecycle colors consistent while the PR loads and after field capture.
pub(crate) fn status_capture(value: &str) -> &'static str {
    if value.eq_ignore_ascii_case("open") {
        "ForgeStatusOpen"
    } else if value.eq_ignore_ascii_case("closed") || value.eq_ignore_ascii_case("merged") {
        "ForgeStatusClosed"
    } else {
        "ForgeStatusFetching"
    }
}

/// Compare captured text against GitHub's canonical ordering and spelling.
pub(crate) fn equivalent(region: &str, submitted: &str, observed: &str) -> bool {
    if submitted == observed {
        return true;
    }
    let parse = match region {
        "assignees" => parse_assignees,
        "labels" => parse_labels,
        "status" => return submitted.eq_ignore_ascii_case(observed),
        _ => return false,
    };
    let names = |text: &str| {
        parse(text).map(|tokens| {
            tokens
                .into_iter()
                .map(|token| token.to_lowercase())
                .collect::<std::collections::BTreeSet<_>>()
        })
    };
    matches!((names(submitted), names(observed)), (Ok(left), Ok(right)) if left == right)
}

/// Align generated and picker values at the same column.
fn prefix(name: &str) -> String {
    let label = format!("{name}:");
    format!("{label:<13}")
}
