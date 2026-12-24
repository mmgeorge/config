use std::collections::HashMap;
use std::fmt;

use forge_exchange::turn::ToolAddress;

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
/// Identifies one rendered occurrence within its owning presentation lifetime.
pub struct DisplayId(DisplayIdentity);

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
enum DisplayIdentity {
    Live(usize),
    Indexed(i64),
    History { event_id: i64, occurrence: usize },
}

impl serde::Serialize for DisplayId {
    fn serialize<Serializer: serde::Serializer>(
        &self,
        serializer: Serializer,
    ) -> Result<Serializer::Ok, Serializer::Error> {
        serializer.collect_str(self)
    }
}

impl DisplayId {
    /// Get a stable display identity for an indexed opening across history pages.
    pub fn indexed(event_id: i64) -> Self {
        Self(DisplayIdentity::Indexed(event_id))
    }

    /// Parse an exact tool node identifier emitted by the renderer.
    pub fn from_node(node: &str) -> Option<Self> {
        let source = node.strip_prefix("display:")?.strip_suffix(":tool")?;
        if let Some(event_id) = source.strip_prefix("indexed:") {
            return event_id.parse().ok().map(Self::indexed);
        }
        if let Some(scoped) = source.strip_prefix("history:") {
            let (event_id, occurrence) = scoped.split_once(':')?;
            return Some(Self(DisplayIdentity::History {
                event_id: event_id.parse().ok()?,
                occurrence: occurrence.parse().ok()?,
            }));
        }
        source
            .parse()
            .ok()
            .map(|id| Self(DisplayIdentity::Live(id)))
    }

    /// Identify an occurrence assigned by the current presentation.
    pub fn live(occurrence: usize) -> Self {
        Self(DisplayIdentity::Live(occurrence))
    }

    /// Identify a repeated display within one historical event.
    pub fn history(event_id: i64, occurrence: usize) -> Self {
        Self(DisplayIdentity::History {
            event_id,
            occurrence,
        })
    }
}

impl fmt::Display for DisplayId {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            DisplayIdentity::Live(id) => write!(formatter, "display:{id}"),
            DisplayIdentity::Indexed(id) => write!(formatter, "display:indexed:{id}"),
            DisplayIdentity::History {
                event_id,
                occurrence,
            } => {
                write!(formatter, "display:history:{event_id}:{occurrence}")
            }
        }
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
struct DisplayKey {
    entry_id: String,
    source: DisplaySource,
    scope: Option<String>,
    occurrence: usize,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq)]
enum DisplaySource {
    Tool(ToolAddress),
    Check {
        id: String,
    },
    TestCase {
        command: String,
        item: forge_checks::adapter::TestItemId,
    },
}

/// Keep display assignments stable while their source is in the transcript.
#[derive(Clone, Default)]
pub struct DisplayRegistry {
    id: HashMap<DisplayKey, DisplayId>,
    next: usize,
    history_event: Option<i64>,
}

/// Assign display identities for the current entry and render pass.
pub struct EntryDisplayIds<'registry> {
    registry: &'registry mut DisplayRegistry,
    entry_id: String,
    occurrence: HashMap<(ToolAddress, Option<String>), usize>,
}

impl DisplayRegistry {
    /// Name the independently rendered detail rows by their durable introduction.
    pub fn for_history(event_id: i64) -> Self {
        Self {
            history_event: Some(event_id),
            ..Self::default()
        }
    }

    /// Assign IDs for the blocks in an entry.
    pub fn for_entry(&mut self, entry_id: String) -> EntryDisplayIds<'_> {
        EntryDisplayIds {
            registry: self,
            entry_id,
            occurrence: HashMap::new(),
        }
    }

    /// Release IDs for a source that left the transcript.
    pub fn retire_entry(&mut self, entry_id: &str) {
        self.id.retain(|key, _| key.entry_id != entry_id);
    }

    /// List top-level tool identities for one source.
    pub fn tools<'registry>(
        &'registry self,
        entry_id: &'registry str,
    ) -> impl Iterator<Item = (&'registry ToolAddress, DisplayId)> {
        self.id.iter().filter_map(move |(key, &id)| {
            if key.entry_id == entry_id
                && key.scope.is_none()
                && let DisplaySource::Tool(source) = &key.source
            {
                Some((source, id))
            } else {
                None
            }
        })
    }

    fn identify(&mut self, key: DisplayKey) -> DisplayId {
        *self.id.entry(key).or_insert_with(|| {
            let id = self.history_event.map_or_else(
                || DisplayId::live(self.next),
                |event_id| DisplayId::history(event_id, self.next),
            );
            self.next += 1;
            id
        })
    }

    /// Find the first top-level display of a tool within one source.
    pub fn tool(&self, entry_id: &str, source: &ToolAddress) -> Option<DisplayId> {
        self.id
            .get(&DisplayKey {
                entry_id: entry_id.to_owned(),
                source: DisplaySource::Tool(source.clone()),
                scope: None,
                occurrence: 0,
            })
            .copied()
    }

    /// Find the unique top-level display of a tool across sources.
    pub fn source_tool(&self, identity: &ToolAddress) -> Option<DisplayId> {
        let mut found = self
            .id
            .iter()
            .filter_map(|(key, id)| {
                matches!(&key.source, DisplaySource::Tool(source) if source == identity)
                    .then_some((key, *id))
            })
            .filter(|(key, _)| key.scope.is_none() && key.occurrence == 0);
        let (_, id) = found.next()?;
        found.all(|(_, other)| other == id).then_some(id)
    }
}

impl EntryDisplayIds<'_> {
    /// Keep a test row's identity stable when discovery or failure ordering changes.
    pub fn test_case(
        &mut self,
        command: &str,
        item: &forge_checks::adapter::TestItemId,
    ) -> DisplayId {
        let key = DisplayKey {
            entry_id: self.entry_id.clone(),
            source: DisplaySource::TestCase {
                command: command.to_owned(),
                item: item.clone(),
            },
            scope: None,
            occurrence: 0,
        };
        self.registry.identify(key)
    }
    /// Assign the next display occurrence of the tool in this source and scope.
    pub fn tool(&mut self, source: ToolAddress, scope: Option<&str>) -> DisplayId {
        let scope = scope.map(str::to_owned);
        let occurrence = self
            .occurrence
            .entry((source.clone(), scope.clone()))
            .or_default();
        let key = DisplayKey {
            entry_id: self.entry_id.clone(),
            source: DisplaySource::Tool(source),
            scope,
            occurrence: *occurrence,
        };
        *occurrence += 1;
        self.registry.identify(key)
    }

    /// Assign a stable display ID for a check.
    pub fn check(&mut self, id: &str) -> DisplayId {
        let key = DisplayKey {
            entry_id: self.entry_id.clone(),
            source: DisplaySource::Check { id: id.to_owned() },
            scope: None,
            occurrence: 0,
        };
        self.registry.identify(key)
    }

    /// Find the unique top-level display of a tool across sources.
    pub fn source_tool(&self, identity: &ToolAddress) -> Option<DisplayId> {
        self.registry.source_tool(identity)
    }
}
