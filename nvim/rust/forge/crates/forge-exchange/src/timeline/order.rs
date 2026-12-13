//! Stable display positions shared by saved rows and live projections.

/// Compare original timestamps, breaking ties by row family and numeric database ID.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub struct DisplayOrder(pub i64, pub DisplayKind, pub i64);

#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub enum DisplayKind {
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
