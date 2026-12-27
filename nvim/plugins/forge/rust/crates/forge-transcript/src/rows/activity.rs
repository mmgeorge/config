use forge_buffer::identity::BlockId;
use forge_exchange::{EntryPart, ExchangeContentView, ExchangeNode, agent::ChildSummary};

use crate::action::TranscriptAction;

/// Placeholder for an exchange that has yet to show its first commentary.
pub(crate) const INITIAL_COMMENTARY: &str = "Considering initial steps";

/// Display categories that establish a commentary fold boundary.
pub(crate) enum ActivityPart {
    Commentary { has_activity: bool },
    Activity,
    Event,
    Boundary,
}

impl ActivityPart {
    /// Classify a live part using the same categories as saved rows.
    pub(crate) fn exchange(content: &ExchangeContentView<'_>, part: &EntryPart<'_>) -> Self {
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
                    _ => false,
                }) =>
            {
                Self::Boundary
            }
            EntryPart::Event(nodes)
                if nodes.iter().any(|node| match node {
                    ExchangeNode::InstructionRead { .. }
                    | ExchangeNode::AgentInteraction { .. } => true,
                    ExchangeNode::ExchangeInput { prompt } => prompt.is_user_text(),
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
pub(crate) fn commentary_sections(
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

/// Identify a child launch and its navigation target independently of row layout.
pub(crate) fn spawn(
    exchange_id: &str,
    child: &ChildSummary,
) -> (BlockId, String, TranscriptAction) {
    (
        BlockId(format!("{exchange_id}:spawn:{}", child.key)),
        crate::agent::summary::spawn_label(child),
        crate::agent::summary::child_action(exchange_id, &child.key),
    )
}

/// Label an instruction file with its path from the working or home directory.
pub(crate) fn instruction_label(path: &str) -> String {
    format!("≡ Instruction · {}", instruction_display_path(path))
}

fn instruction_display_path(path: &str) -> String {
    use std::path::Path;

    let path = Path::new(path);
    if let Ok(working_directory) = std::env::current_dir()
        && let Ok(relative_path) = path.strip_prefix(&working_directory)
    {
        return relative_path.display().to_string();
    }
    for home_directory in ["HOME", "USERPROFILE"]
        .into_iter()
        .filter_map(std::env::var_os)
        .map(std::path::PathBuf::from)
    {
        if let Ok(relative_path) = path.strip_prefix(home_directory) {
            return format!("~{}{}", std::path::MAIN_SEPARATOR, relative_path.display());
        }
    }
    path.display().to_string()
}

/// Consecutive observations that can be shown under one heading.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum ContentGroupKind {
    Instructions,
    SpawnedAgents,
    InteractedAgents,
}

impl ContentGroupKind {
    /// Format the header for this group.
    pub(crate) fn heading(self, count: usize) -> String {
        match self {
            Self::Instructions => format!("≡ Loaded {count} instructions"),
            Self::SpawnedAgents => format!("Spawned {count} agents"),
            Self::InteractedAgents => format!("Interacted with {count} agents"),
        }
    }

    /// Identify a group by its first observation, preserving the fold when more rows arrive.
    pub(crate) fn id(self, exchange_id: &str, first: &str) -> String {
        let key = match self {
            Self::Instructions => "instructions",
            Self::SpawnedAgents => "spawned-agents",
            Self::InteractedAgents => "interacted-agents",
        };
        format!("{exchange_id}:activity-group:{key}:{first}")
    }
}
