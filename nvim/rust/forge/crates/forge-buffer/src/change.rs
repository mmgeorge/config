//! Source-relative scopes for commands on two-sided change lists.

use serde::{Deserialize, Serialize};
use std::ops::Range;

/// One changed source line within the captured comparison.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ChangeLine {
    Before(usize),
    After(usize),
}

/// Zero-context ranges of one executable change, or its intersection with a declaration.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct ChangeRange {
    pub before: Range<usize>,
    pub after: Range<usize>,
}

impl ChangeRange {
    /// Enumerate changed lines without including display context.
    pub fn lines(&self) -> impl Iterator<Item = ChangeLine> {
        self.before
            .clone()
            .map(ChangeLine::Before)
            .chain(self.after.clone().map(ChangeLine::After))
    }
}

/// Identify the file, raw changes, or exact changed line represented by a block.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ChangeTarget {
    File {
        total: Option<usize>,
    },
    Group {
        ranges: Vec<ChangeRange>,
    },
    Line {
        range: ChangeRange,
        line: ChangeLine,
    },
    Context,
}

/// Bind the displayed block to its canonical file, not its section-specific heading.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct ChangeScope {
    pub file: String,
    #[serde(flatten)]
    pub target: ChangeTarget,
}
