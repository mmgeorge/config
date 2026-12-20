//! Stable display positions shared by saved rows and live projections.

/// Compare timeline groups, then timestamps, row families, and numeric database IDs.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct DisplayOrder(pub i64, pub DisplayKind, pub i64);

impl Ord for DisplayOrder {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        (self.1.group(), self.0, self.1, self.2).cmp(&(
            other.1.group(),
            other.0,
            other.1,
            other.2,
        ))
    }
}

impl PartialOrd for DisplayOrder {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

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
    /// Exchange displayed in a fork's inherited prefix.
    InheritedExchange,
    /// Boundary between inherited exchanges and the fork's local activity.
    ForkNotice,
}

impl DisplayKind {
    fn group(self) -> u8 {
        match self {
            Self::InheritedExchange => 0,
            Self::ForkNotice => 1,
            Self::Exchange
            | Self::Tool
            | Self::Skill
            | Self::Instruction
            | Self::Text
            | Self::Steer
            | Self::Compaction
            | Self::Question
            | Self::Notice => 2,
        }
    }
}
