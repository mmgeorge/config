//! Shared presentation for GitHub issue and pull request field rows.

use forge_buffer::block::{BufferBlock, Gutter, TextChunk, TextPosition};
use forge_github::header::{parse_assignees, parse_labels};

/// Place a field name such as `Title` outside the value's searchable bytes.
pub fn label(block: &mut BufferBlock, name: &str) {
    let prefix = format!("{name}:");
    block.metadata.gutter.push(Gutter {
        placement: Default::default(),
        position: TextPosition { row: 0, column: 0 },
        chunk: vec![TextChunk {
            text: format!("{prefix:<13}"),
            capture: "ForgeStatusLabel".into(),
        }],
        priority: 110,
    });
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
