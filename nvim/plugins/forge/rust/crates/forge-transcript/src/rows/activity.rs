use forge_exchange::{EntryPart, ExchangeContentView, ExchangeNode, InputIntent};

/// Placeholder for an exchange that has yet to show its first commentary.
pub const INITIAL_COMMENTARY: &str = "Considering initial steps";

/// Display categories that establish a commentary fold boundary.
pub enum ActivityPart {
    Commentary { has_activity: bool },
    Activity,
    Event,
    Boundary,
}

impl ActivityPart {
    /// Classify a live part using the same categories as saved rows.
    pub fn exchange(content: &ExchangeContentView<'_>, part: &EntryPart<'_>) -> Self {
        match part {
            EntryPart::Commentary(index) => {
                let thought = &content.commentary[*index];
                if thought.message.is_some() || thought.initial_heading {
                    Self::Commentary {
                        has_activity: thought.has_activity(),
                    }
                } else {
                    Self::Activity
                }
            }
            EntryPart::Event(nodes)
                if nodes.iter().any(|node| match node {
                    ExchangeNode::QuestionPresented { .. } | ExchangeNode::TurnContent { .. } => {
                        true
                    }
                    ExchangeNode::ExchangeInput { prompt } => {
                        !matches!(prompt.intent, InputIntent::User { .. })
                    }
                    _ => false,
                }) =>
            {
                Self::Boundary
            }
            EntryPart::Event(nodes)
                if nodes.iter().any(|node| match node {
                    ExchangeNode::InstructionRead { .. }
                    | ExchangeNode::SkillRead { .. }
                    | ExchangeNode::AgentInteraction { .. } => true,
                    ExchangeNode::ExchangeInput { prompt } => matches!(
                        prompt.intent,
                        InputIntent::User {
                            content: forge_exchange::input::UserInputContent::UserText { .. }
                        }
                    ),
                    _ => false,
                }) =>
            {
                Self::Activity
            }
            EntryPart::Event(_) => Self::Event,
        }
    }
}

/// Steers split tool groups but leave later activity under the same commentary.
/// Reads and steers belong to the commentary even before another tool starts.
pub fn commentary_sections(
    parts: impl Iterator<Item = ActivityPart>,
) -> Vec<std::ops::RangeInclusive<usize>> {
    let mut sections = Vec::new();
    let mut commentary = None;
    let mut last_activity = None;
    for (index, part) in parts.chain([ActivityPart::Boundary]).enumerate() {
        match part {
            ActivityPart::Commentary { .. } | ActivityPart::Boundary => {
                if let (Some(start), Some(end)) = (commentary.take(), last_activity.take()) {
                    sections.push(start..=end);
                }
                if let ActivityPart::Commentary { has_activity } = part {
                    commentary = Some(index);
                    last_activity = has_activity.then_some(index);
                }
            }
            ActivityPart::Activity => last_activity = Some(index),
            ActivityPart::Event => {}
        }
    }
    sections
}

/// Consecutive observations that can be shown under one heading.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum ContentGroupKind {
    Instructions,
    Skills,
    SpawnedAgents,
    InteractedAgents,
}

impl ContentGroupKind {
    /// Format the header for this group.
    pub fn heading(self, count: usize) -> String {
        match self {
            Self::Instructions => format!("≡ Loaded {count} instructions"),
            Self::Skills => format!("≡ Used {count} skills"),
            Self::SpawnedAgents => format!("Spawned {count} agents"),
            Self::InteractedAgents => format!("Interacted with {count} agents"),
        }
    }

    /// Get the stable group segment of an entry ID.
    pub fn key(self) -> &'static str {
        match self {
            Self::Instructions => "instructions",
            Self::Skills => "skills",
            Self::SpawnedAgents => "spawned-agents",
            Self::InteractedAgents => "interacted-agents",
        }
    }
}
