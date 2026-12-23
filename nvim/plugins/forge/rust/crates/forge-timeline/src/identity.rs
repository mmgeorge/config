pub use forge_transcript::identity::DisplayId;
use std::collections::HashMap;

use forge_exchange::turn::ToolAddress;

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
        item: forge_checks::adapter::TestItemId,
    },
}

#[derive(Clone, Default)]
/// Keeps display assignments stable while their source is in the presentation.
pub struct DisplayRegistry {
    id: HashMap<DisplayKey, DisplayId>,
    next: usize,
    history_event: Option<i64>,
}

pub struct DisplayProjection<'registry> {
    registry: &'registry mut DisplayRegistry,
    owner: String,
    occurrence: HashMap<(ToolAddress, Option<String>), usize>,
}

impl DisplayRegistry {
    /// Name the independently projected detail rows by their durable introduction.
    pub fn for_history(event_id: i64) -> Self {
        Self {
            history_event: Some(event_id),
            ..Self::default()
        }
    }

    pub fn project(&mut self, owner: String) -> DisplayProjection<'_> {
        DisplayProjection {
            registry: self,
            owner,
            occurrence: HashMap::new(),
        }
    }

    pub fn retire_owner(&mut self, owner: &str) {
        self.id.retain(|key, _| key.owner != owner);
    }

    pub fn tools<'registry>(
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
            let id = self.history_event.map_or_else(
                || DisplayId::live(self.next),
                |event_id| DisplayId::history(event_id, self.next),
            );
            self.next += 1;
            id
        })
    }

    pub fn tool(&self, owner: &str, source: &ToolAddress) -> Option<DisplayId> {
        self.id
            .get(&DisplayKey {
                owner: owner.to_owned(),
                source: DisplaySource::Tool(source.clone()),
                scope: None,
                occurrence: 0,
            })
            .copied()
    }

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

impl DisplayProjection<'_> {
    /// Keep a test row's identity stable when discovery or failure ordering changes.
    pub fn test_case(
        &mut self,
        command: &str,
        item: &forge_checks::adapter::TestItemId,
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
    pub fn tool(&mut self, source: ToolAddress, scope: Option<&str>) -> DisplayId {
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

    pub fn check(&mut self, id: &str) -> DisplayId {
        let key = DisplayKey {
            owner: self.owner.clone(),
            source: DisplaySource::Check { id: id.to_owned() },
            scope: None,
            occurrence: 0,
        };
        self.registry.identify(key)
    }

    pub fn source_tool(&self, identity: &ToolAddress) -> Option<DisplayId> {
        self.registry.source_tool(identity)
    }
}
