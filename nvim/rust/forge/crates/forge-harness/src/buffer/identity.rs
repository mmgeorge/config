use std::collections::HashMap;
use std::fmt;

use crate::turn::ToolAddress;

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
    pub(crate) fn indexed(event_id: i64) -> Self {
        Self(DisplayIdentity::Indexed(event_id))
    }

    pub(super) fn from_node(node: &str) -> Option<Self> {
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

    #[cfg(test)]
    pub(crate) fn test() -> Self {
        Self(DisplayIdentity::Live(0))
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
    owner: String,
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
        item: crate::checks::adapter::TestItemId,
    },
}

#[derive(Clone, Default)]
/// Keeps display assignments stable while their source is in the presentation.
pub struct DisplayRegistry {
    id: HashMap<DisplayKey, DisplayId>,
    next: usize,
    history_event: Option<i64>,
}

pub(super) struct DisplayProjection<'registry> {
    registry: &'registry mut DisplayRegistry,
    owner: String,
    occurrence: HashMap<(ToolAddress, Option<String>), usize>,
}

impl DisplayRegistry {
    /// Name the independently projected detail rows by their durable introduction.
    pub(crate) fn for_history(event_id: i64) -> Self {
        Self {
            history_event: Some(event_id),
            ..Self::default()
        }
    }

    pub(super) fn project(&mut self, owner: String) -> DisplayProjection<'_> {
        DisplayProjection {
            registry: self,
            owner,
            occurrence: HashMap::new(),
        }
    }

    pub(super) fn retire_owner(&mut self, owner: &str) {
        self.id.retain(|key, _| key.owner != owner);
    }

    pub(super) fn tools<'registry>(
        &'registry self,
        owner: &'registry str,
    ) -> impl Iterator<Item = (&'registry ToolAddress, DisplayId)> {
        self.id.iter().filter_map(move |(key, &id)| {
            if key.owner == owner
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
            let id = DisplayId(self.history_event.map_or(
                DisplayIdentity::Live(self.next),
                |event_id| DisplayIdentity::History {
                    event_id,
                    occurrence: self.next,
                },
            ));
            self.next += 1;
            id
        })
    }

    pub(super) fn tool(&self, owner: &str, source: &ToolAddress) -> Option<DisplayId> {
        self.id
            .get(&DisplayKey {
                owner: owner.to_owned(),
                source: DisplaySource::Tool(source.clone()),
                scope: None,
                occurrence: 0,
            })
            .copied()
    }

    pub(super) fn source_tool(&self, identity: &ToolAddress) -> Option<DisplayId> {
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

impl DisplayProjection<'_> {
    /// Keep a test row's identity stable when discovery or failure ordering changes.
    pub(super) fn test_case(
        &mut self,
        command: &str,
        item: &crate::checks::adapter::TestItemId,
    ) -> DisplayId {
        let key = DisplayKey {
            owner: self.owner.clone(),
            source: DisplaySource::TestCase {
                command: command.to_owned(),
                item: item.clone(),
            },
            scope: None,
            occurrence: 0,
        };
        self.registry.identify(key)
    }
    pub(super) fn tool(&mut self, source: ToolAddress, scope: Option<&str>) -> DisplayId {
        let scope = scope.map(str::to_owned);
        let occurrence = self
            .occurrence
            .entry((source.clone(), scope.clone()))
            .or_default();
        let key = DisplayKey {
            owner: self.owner.clone(),
            source: DisplaySource::Tool(source),
            scope,
            occurrence: *occurrence,
        };
        *occurrence += 1;
        self.registry.identify(key)
    }

    pub(super) fn check(&mut self, id: &str) -> DisplayId {
        let key = DisplayKey {
            owner: self.owner.clone(),
            source: DisplaySource::Check { id: id.to_owned() },
            scope: None,
            occurrence: 0,
        };
        self.registry.identify(key)
    }

    pub(super) fn source_tool(&self, identity: &ToolAddress) -> Option<DisplayId> {
        self.registry.source_tool(identity)
    }
}
