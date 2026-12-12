//! Stable display positions shared by saved rows and live projections.

/// Compare original timestamps, breaking ties by row family and numeric database ID.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(crate) struct DisplayOrder(pub(crate) i64, pub(crate) DisplayKind, pub(crate) i64);

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(crate) enum DisplayKind {
    Exchange,
    Tool,
    Skill,
    Instruction,
    Text,
    Steer,
    Compaction,
    Question,
    Notice,
}
