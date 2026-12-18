//! Classification metadata for source-relative syntax decisions.
use std::ops::Range;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Change {
    Preserved,
    Added,
    Removed,
    Insertion,
    Deletion,
    Substitution,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct StructuralRow {
    pub old: Range<usize>,
    pub new: Range<usize>,
    pub change: Change,
}
